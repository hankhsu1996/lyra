#include "lyra/value/format.hpp"

#include <charconv>
#include <cstddef>
#include <cstdint>
#include <format>
#include <memory>
#include <span>
#include <string>
#include <string_view>
#include <system_error>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/simulation_error.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/value/any_value.hpp"
#include "lyra/value/bit_vec.hpp"
#include "lyra/value/byte_string.hpp"
#include "lyra/value/format_parse.hpp"
#include "lyra/value/integral_format.hpp"
#include "lyra/value/integral_fwd.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/managed_ref.hpp"
#include "lyra/value/object_ref.hpp"
#include "lyra/value/real.hpp"
#include "lyra/value/string.hpp"
#include "lyra/value/tagged_union.hpp"
#include "lyra/value/unmanaged_ref.hpp"
#include "lyra/value/wildcard_index.hpp"

namespace lyra::value {

auto TimeUnitSpellingOf(std::int8_t power) -> TimeUnitSpelling {
  std::int8_t unit_power = power;
  while (unit_power % 3 != 0) {
    --unit_power;
  }
  std::uint64_t count = 1;
  for (std::int8_t i = unit_power; i < power; ++i) {
    count *= 10;
  }
  switch (unit_power) {
    case 0:
      return TimeUnitSpelling{.count = count, .unit = "s"};
    case -3:
      return TimeUnitSpelling{.count = count, .unit = "ms"};
    case -6:
      return TimeUnitSpelling{.count = count, .unit = "us"};
    case -9:
      return TimeUnitSpelling{.count = count, .unit = "ns"};
    case -12:
      return TimeUnitSpelling{.count = count, .unit = "ps"};
    case -15:
      return TimeUnitSpelling{.count = count, .unit = "fs"};
    default:
      throw InternalError(std::format("no time unit at 10^{}", power));
  }
}

namespace {

// LRM 21.2.1.2 pads a short field on the left: a hexadecimal, octal or binary
// value with zeros, which "are always displayed" since each digit stands for
// bits of the value, and every other value with spaces, or with zeros where a
// real conversion asks for them (Table 21-2). A `-` moves the padding to the
// right as spaces, as C does when it is given both `-` and `0`, and leaves a
// radix's zeros where they are.
struct FieldPadding {
  char fill;
  bool on_right;
};

auto PaddingOf(const FormatSpec& spec) -> FieldPadding {
  switch (spec.kind) {
    case FormatKind::kHex:
    case FormatKind::kBinary:
    case FormatKind::kOctal:
      return {.fill = '0', .on_right = false};
    case FormatKind::kRealDecimal:
    case FormatKind::kRealExponential:
    case FormatKind::kRealGeneral:
      if (spec.left_align) return {.fill = ' ', .on_right = true};
      return {.fill = spec.zero_pad ? '0' : ' ', .on_right = false};
    case FormatKind::kDecimal:
    case FormatKind::kString:
    case FormatKind::kChar:
    case FormatKind::kAssignmentPattern:
    case FormatKind::kTime:
    case FormatKind::kUnformattedTwoState:
    case FormatKind::kUnformattedFourState:
    case FormatKind::kStrength:
      return {.fill = ' ', .on_right = spec.left_align};
  }
  std::unreachable();
}

// LRM 21.2.1.1 gives Table 21-2's %f, %e and %g C's formatting of the same
// letter, which is what `std::to_chars` writes under the notation each names,
// with printf's precision of 6 where the directive gives none.
auto FormatRealBody(std::chars_format notation, int precision, double v)
    -> std::string {
  const int digits = precision >= 0 ? precision : 6;
  // Room for a sign, the 309 integer digits of the largest double, the point,
  // the fraction, and an exponent.
  std::string room(static_cast<std::size_t>(digits) + 320, '\0');
  const std::to_chars_result converted = std::to_chars(
      std::to_address(room.begin()), std::to_address(room.end()), v, notation,
      digits);
  if (converted.ec != std::errc{}) {
    throw InternalError(
        "FormatRealBody: a real did not fit the room kept for writing one -- "
        "please report this as a bug");
  }
  return {std::to_address(room.begin()), converted.ptr};
}

auto RealConversionText(
    const FormatSpec& spec, std::chars_format notation, double v)
    -> std::string {
  return ApplyFieldWidth(FormatRealBody(notation, spec.precision, v), spec);
}

// The text a real operand gives under any conversion. An integer conversion
// reads the nearest integer, a tie rounded away from zero, as the language
// converts a real to an integral (LRM 6.12.1), held in `Held`: 64 signed bits
// for a real and 32 for a shortreal, the bits each occupies. `time_format` is
// read by `%t` alone.
template <IntegralValue Held, typename Host>
auto FormatRealOperand(
    const FormatSpec& spec, RealValue<Host> value,
    const TimeFormat* time_format) -> std::string {
  switch (spec.kind) {
    case FormatKind::kDecimal:
    case FormatKind::kHex:
    case FormatKind::kBinary:
    case FormatKind::kOctal:
    case FormatKind::kChar:
      return FormatIntegral(
          spec, value.template ToIntegral<Held>().AsWords().View());
    // LRM 21.2.1.1 defines unformatted data for a packed value, an unpacked
    // structure and an unpacked union, and a real is none of them. Only a
    // format string the program computes reaches here.
    case FormatKind::kUnformattedTwoState:
    case FormatKind::kUnformattedFourState:
      throw SimulationError("a real is not written as binary data");
    case FormatKind::kRealDecimal:
      return RealConversionText(spec, std::chars_format::fixed, value.Value());
    case FormatKind::kRealExponential:
      return RealConversionText(
          spec, std::chars_format::scientific, value.Value());
    case FormatKind::kRealGeneral:
      return RealConversionText(
          spec, std::chars_format::general, value.Value());
    // LRM 21.2.1.6: a real element of a pattern prints as it would given no
    // format, which is as %f writes it, and like every element occupies no
    // field of its own.
    case FormatKind::kAssignmentPattern:
      return FormatRealBody(
          std::chars_format::fixed, spec.precision, value.Value());
    case FormatKind::kTime:
      if (time_format == nullptr) {
        throw InternalError(
            "FormatRealOperand: %t is handed no TimeFormat -- please report "
            "this as a bug");
      }
      return FormatRealTime(spec, value.Value(), *time_format);
    // LRM 21.2.1.7 reads 8-bit codes, which a real does not hold, and no
    // conversion makes a string of one (LRM 6.16). Only a format string the
    // program computes reaches here.
    case FormatKind::kString:
      throw SimulationError("a real is not printed by the string conversion");
    // LRM 21.2.1.4 writes the strength of a scalar, which a real holds none of.
    // Only a format string the program computes reaches here.
    case FormatKind::kStrength:
      throw SimulationError("a real is not printed by the strength conversion");
  }
  std::unreachable();
}

}  // namespace

auto ApplyFieldWidth(std::string body, const FormatSpec& spec) -> std::string {
  if (spec.width <= 0) return body;
  const auto target = static_cast<std::size_t>(spec.width);
  if (body.size() >= target) return body;
  const std::size_t pad = target - body.size();
  const FieldPadding padding = PaddingOf(spec);
  if (padding.on_right) {
    body.append(pad, padding.fill);
    return body;
  }
  return std::string(pad, padding.fill) + std::move(body);
}

void Formatter<BitVec>::Format(
    const FormatSpec& spec, const BitVec& value, FormatContext& ctx) {
  // LRM 21.2.1.1 gives an unpacked array of bytes the string conversion and LRM
  // 21.2.1.6 the assignment pattern, which its type renders, and no clause
  // gives it another.
  if (spec.kind != FormatKind::kString) {
    throw SimulationError(
        "an unpacked array of bytes is printed only by the string or the "
        "assignment pattern conversion");
  }
  ctx.out.append(FormatIntegral(spec, value.View()));
}

void Format(const FormatSpec& spec, FormatArg arg, FormatContext& ctx) {
  // LRM 21.2.1.6 renders a value by facts its type declares, which the
  // operand brings with it because nothing here can reach them from a value.
  if (spec.kind == FormatKind::kAssignmentPattern && arg.pattern != nullptr) {
    ctx.out.append(ApplyFieldWidth(std::string{arg.pattern->View()}, spec));
    return;
  }
  if (spec.kind == FormatKind::kStrength && arg.strength != nullptr) {
    ctx.out.append(arg.strength->View());
    return;
  }
  // An operand the clause defines under the assignment pattern and under no
  // other conversion carries no reading for this one, which is a program
  // asking for something the language does not define rather than anything
  // this can answer.
  if (arg.format_fn == nullptr) {
    throw SimulationError(
        "an aggregate is printed only by the assignment pattern conversion");
  }
  arg.format_fn(spec, arg, ctx);
}

void RequireUnformattedConversion(FormatKind kind) {
  if (!WritesUnformattedData(kind)) {
    throw SimulationError(
        "an unpacked structure or union is printed only by the assignment "
        "pattern conversion or as binary data");
  }
}

void RefuseUnreadMembers(FormatKind kind) {
  RequireUnformattedConversion(kind);
  throw SimulationError("{}", kInconsistentMemberRead);
}

auto WritesUnformattedData(FormatKind kind) -> bool {
  switch (kind) {
    case FormatKind::kUnformattedTwoState:
    case FormatKind::kUnformattedFourState:
      return true;
    case FormatKind::kDecimal:
    case FormatKind::kHex:
    case FormatKind::kBinary:
    case FormatKind::kOctal:
    case FormatKind::kString:
    case FormatKind::kChar:
    case FormatKind::kRealDecimal:
    case FormatKind::kRealExponential:
    case FormatKind::kRealGeneral:
    case FormatKind::kAssignmentPattern:
    case FormatKind::kTime:
    case FormatKind::kStrength:
      return false;
  }
  std::unreachable();
}

auto Format(
    std::span<const PrintItem> items, const TimeFormat& time_format,
    base::SourceLocation at) -> ByteString {
  const base::SourceLocationScope bound(at);
  FormatContext ctx(time_format);
  for (const PrintItem& item : items) {
    std::visit(
        Overloaded{
            [&](const PrintLiteralItem& lit) {
              ctx.out.append(std::string_view{lit.data, lit.size});
            },
            [&](const PrintValueItem& v) { Format(v.spec, v.arg, ctx); },
        },
        item.Form());
  }
  return ByteString(std::move(ctx.out));
}

auto FormatRuntime(
    const String& format, std::span<const FormatArg> args,
    const String& scope_path, const String& library_binding,
    const TimeFormat& time_format, std::int64_t timeunit_power,
    base::SourceLocation at) -> ByteString {
  const base::SourceLocationScope bound(at);
  const auto power = static_cast<std::int32_t>(timeunit_power);
  const FormatParseResult parsed = ParseFormatString(format.View());
  switch (parsed.error) {
    case FormatParseError::kNone:
      break;
    case FormatParseError::kWidthOverflow:
    case FormatParseError::kPrecisionOverflow:
      throw SimulationError::LimitOfTheTool(
          "a field width or a precision above 2147483647 in a format string is "
          "not yet supported");
    case FormatParseError::kUnknownSpecifier:
    case FormatParseError::kModifierNotPermitted:
      throw SimulationError(
          "the format string is malformed at offset {}", parsed.error_offset);
  }

  FormatContext ctx(time_format);
  const FormatArg path_arg{scope_path};
  const FormatArg binding_arg{library_binding};
  std::size_t next_arg = 0;
  for (const FormatDirective& directive : parsed.directives) {
    const auto spec = [&](FormatKind kind) {
      FormatSpec s;
      s.kind = kind;
      s.width = directive.modifiers.width;
      s.precision = directive.modifiers.precision;
      s.zero_pad = directive.modifiers.zero_pad;
      s.left_align = directive.modifiers.left_align;
      s.timeunit_power = power;
      return s;
    };
    switch (directive.role) {
      case FormatDirective::Role::kLiteral:
        ctx.out.append(directive.literal);
        break;
      case FormatDirective::Role::kModulePath:
        Format(spec(FormatKind::kString), path_arg, ctx);
        break;
      case FormatDirective::Role::kLibraryBinding:
        Format(spec(FormatKind::kString), binding_arg, ctx);
        break;
      case FormatDirective::Role::kValue:
        // LRM 21.3.3: a directive with no operand left to take contributes
        // nothing and the format continues, rather than aborting the run.
        if (next_arg < args.size()) {
          Format(spec(directive.kind), args[next_arg], ctx);
          ++next_arg;
        }
        break;
    }
  }
  return ByteString(std::move(ctx.out));
}

auto FormatAsString(
    std::span<const PrintItem> items, const TimeFormat& time_format,
    base::SourceLocation at) -> String {
  return String::FromLiteralText(Format(items, time_format, at));
}

auto FormatRuntimeAsString(
    const String& format, std::span<const FormatArg> args,
    const String& scope_path, const String& library_binding,
    const TimeFormat& time_format, std::int64_t timeunit_power,
    base::SourceLocation at) -> String {
  return String::FromLiteralText(FormatRuntime(
      format, args, scope_path, library_binding, time_format, timeunit_power,
      at));
}

auto FormatIntegralOperand(
    const FormatSpec& spec, const ConstIntegralView& value,
    const TimeFormat* time_format) -> std::string {
  switch (spec.kind) {
    case FormatKind::kDecimal:
    case FormatKind::kHex:
    case FormatKind::kBinary:
    case FormatKind::kOctal:
    case FormatKind::kChar:
    case FormatKind::kString:
    case FormatKind::kUnformattedTwoState:
    case FormatKind::kUnformattedFourState:
    case FormatKind::kStrength:
      return FormatIntegral(spec, value);
    // A real conversion writes the real the language converts the value to
    // (LRM 6.12.1).
    case FormatKind::kRealDecimal:
    case FormatKind::kRealExponential:
    case FormatKind::kRealGeneral:
      return FormatRealOperand<LongInt>(
          spec, Real::ConvertFromIntegral(value), time_format);
    // LRM 21.2.1.6: an integral element of an assignment pattern prints "as it
    // would unformatted", and the default $display radix is decimal. It
    // occupies no field: the white space a pattern carries is the tool's to
    // choose, and an element sits inside a pattern rather than in the columns
    // the directive asked of the whole. The rewrite is here rather than at
    // whatever reached the element, so an integral answers alike whether it is
    // the whole operand or one position of a pattern something else composed.
    case FormatKind::kAssignmentPattern: {
      FormatSpec element_spec = spec;
      element_spec.kind = FormatKind::kDecimal;
      element_spec.width = 0;
      return FormatIntegral(element_spec, value);
    }
    case FormatKind::kTime:
      if (time_format == nullptr) {
        throw InternalError(
            "FormatIntegralOperand: %t is handed no TimeFormat -- please "
            "report this as a bug");
      }
      return FormatIntegralTime(spec, value, *time_format);
  }
  std::unreachable();
}

void Formatter<AnyValue>::Format(
    const FormatSpec& spec, const AnyValue& value, FormatContext& ctx) {
  const std::vector<std::uint64_t> words = WildcardIndexWords(value);
  ctx.out.append(FormatIntegralOperand(
      spec,
      ConstIntegralView{
          .value = words,
          .unknown = {},
          .width = words.size() * 64U,
          .signedness = Signedness::kUnsigned},
      nullptr));
}

void Formatter<String>::Format(
    const FormatSpec& spec, const String& value, FormatContext& ctx) {
  if (spec.kind == FormatKind::kTime) {
    // LRM 21.2.1.3.
    throw SimulationError("a string operand cannot be formatted as '%t'");
  }
  // LRM 21.2.1.1 defines unformatted data for a packed value, an unpacked
  // structure and an unpacked union, and a string is none of them.
  if (WritesUnformattedData(spec.kind)) {
    throw SimulationError("a string is not written as binary data");
  }
  // LRM 21.2.1.4 writes the strength of a scalar, which a string holds none of.
  if (spec.kind == FormatKind::kStrength) {
    throw SimulationError("a string is not printed by the strength conversion");
  }
  // LRM 21.2.1.6: a string element of an assignment pattern prints quoted, and
  // like every element occupies no field of its own.
  if (spec.kind == FormatKind::kAssignmentPattern) {
    ctx.out.append("\"").append(value.View()).append("\"");
    return;
  }
  ctx.out.append(ApplyFieldWidth(std::string{value.View()}, spec));
}

namespace {

auto FormatHandleIdentity(const FormatSpec& spec, const void* identity)
    -> std::string {
  if (spec.kind != FormatKind::kAssignmentPattern) {
    // LRM 21.2.1.6.
    throw SimulationError(
        "a handle is printed only by the assignment pattern conversion");
  }
  if (identity == nullptr) {
    return std::string{"null"};
  }
  return std::format("{}", identity);
}

}  // namespace

void Formatter<UnmanagedRef>::Format(
    const FormatSpec& spec, const UnmanagedRef& value, FormatContext& ctx) {
  ctx.out.append(FormatHandleIdentity(spec, value.Address()));
}

void Formatter<ObjectRef>::Format(
    const FormatSpec& spec, const ObjectRef& value, FormatContext& ctx) {
  ctx.out.append(FormatHandleIdentity(spec, value.Handle().Share().get()));
}

void Formatter<Real>::Format(
    const FormatSpec& spec, const Real& value, FormatContext& ctx) {
  ctx.out.append(
      FormatRealOperand<LongInt>(spec, value, &ctx.time_format.get()));
}

void Formatter<ShortReal>::Format(
    const FormatSpec& spec, const ShortReal& value, FormatContext& ctx) {
  ctx.out.append(FormatRealOperand<Int>(spec, value, &ctx.time_format.get()));
}

FormatSpec::FormatSpec(
    std::int64_t kind, std::int64_t width, std::int64_t precision,
    std::int64_t zero_pad, std::int64_t left_align, std::int64_t timeunit_power)
    : kind(static_cast<FormatKind>(kind)),
      width(static_cast<std::int32_t>(width)),
      precision(static_cast<std::int32_t>(precision)),
      zero_pad(zero_pad != 0),
      left_align(left_align != 0),
      timeunit_power(static_cast<std::int32_t>(timeunit_power)) {
}

auto PrintItem::Text(const char* text, std::uint64_t length) -> PrintItem {
  return PrintItem(
      PrintLiteralItem{
          .data = text, .size = static_cast<std::uint32_t>(length)});
}

}  // namespace lyra::value
