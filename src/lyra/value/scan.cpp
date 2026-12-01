#include "lyra/value/scan.hpp"

#include <cstddef>
#include <cstdint>
#include <cstdlib>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <utility>
#include <variant>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/simulation_error.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/real.hpp"
#include "lyra/value/string.hpp"

namespace lyra::value {

namespace {

[[nodiscard]] auto IsAsciiWhitespace(int ch) -> bool {
  return ch == ' ' || ch == '\t' || ch == '\n' || ch == '\r' || ch == '\f' ||
         ch == '\v';
}

[[nodiscard]] auto IsDecDigit(int ch) -> bool {
  return ch >= '0' && ch <= '9';
}

constexpr int kNoByte = ScanInput::kNoByte;

void SkipSourceWhitespace(ScanInput& src) {
  while (true) {
    const int ch = src.Peek();
    if (ch == kNoByte || !src.IsWhitespace(ch)) {
      return;
    }
    src.Consume();
  }
}

[[nodiscard]] auto RequireIntegralTarget(
    const ScanTarget& target, std::string_view spec) -> const IntegralView& {
  const auto* slot = std::get_if<IntegralView>(&target);
  if (slot == nullptr) {
    throw SimulationError(
        "the '$sscanf' or '$fscanf' conversion '%{}' expects an integral "
        "output argument, but the corresponding actual is not integral",
        spec);
  }
  return *slot;
}

[[nodiscard]] auto RequireStringTarget(
    const ScanTarget& target, std::string_view spec) -> value::String* {
  auto* const* slot = std::get_if<value::String*>(&target);
  if (slot == nullptr) {
    throw SimulationError(
        "the '$sscanf' or '$fscanf' conversion '%{}' expects a string output "
        "argument, but the corresponding actual is not a string",
        spec);
  }
  return *slot;
}

// LRM 21.3.4.3 Table 21-7 `%d`. Either a sign-prefixed decimal digit run
// (with `_` separators) or a single x/X/z/Z/? standing for every bit.
// `max_width == 0` means no limit; non-zero caps the characters taken, the
// sign among them, as C's scanf counts a field (C17 7.21.6.2).
[[nodiscard]] auto ReadDecimal(ScanInput& src, std::size_t max_width)
    -> std::optional<ScanField> {
  int ch = src.Peek();
  if (ch == kNoByte) return std::nullopt;

  std::size_t consumed = 0;
  auto can_consume = [&]() { return max_width == 0 || consumed < max_width; };

  if (ch == 'x' || ch == 'X') {
    if (!can_consume()) return std::nullopt;
    src.Consume();
    return FilledField(FourStateBit::kUnknown);
  }
  if (ch == 'z' || ch == 'Z' || ch == '?') {
    if (!can_consume()) return std::nullopt;
    src.Consume();
    return FilledField(FourStateBit::kHighImpedance);
  }

  bool negative = false;
  bool had_sign = false;
  if (ch == '+' || ch == '-') {
    negative = (ch == '-');
    had_sign = true;
    src.Consume();
    ++consumed;
    ch = src.Peek();
  }

  if (!IsDecDigit(ch)) {
    if (had_sign) {
      src.Unget(negative ? '-' : '+');
    }
    return std::nullopt;
  }

  std::string run;
  std::size_t digits = 0;
  while (ch != kNoByte && can_consume() && (IsDecDigit(ch) || ch == '_')) {
    run.push_back(static_cast<char>(ch));
    digits += ch == '_' ? 0U : 1U;
    src.Consume();
    ++consumed;
    ch = src.Peek();
  }
  // A width the sign used up leaves no digit, which is no number.
  if (digits == 0) return std::nullopt;
  WrittenWords number(
      IntegralShape{
          .width = DecimalWidth(digits),
          .signedness = Signedness::kSigned,
          .domain = StateDomain::kTwoState});
  FromDecimalDigits(number.MutableView(), run, negative);
  return number;
}

// LRM 21.3.4.3 Table 21-7 `%b`, `%o`, `%h` / `%x`: the run of characters that
// are digits of the radix, an x, a z or `?` standing for a whole digit, or the
// `_` that separates digits. A run holding no digit at all is no value.
[[nodiscard]] auto ReadDigits(
    ScanInput& src, std::size_t max_width, DigitRadix radix)
    -> std::optional<ScanField> {
  std::string run;
  std::size_t digits = 0;
  while (max_width == 0 || run.size() < max_width) {
    const int ch = src.Peek();
    if (ch == kNoByte) {
      break;
    }
    const auto c = static_cast<char>(ch);
    const bool is_digit = IsDigit(c, radix);
    if (!is_digit && c != '_') {
      break;
    }
    digits += is_digit ? 1U : 0U;
    run.push_back(c);
    src.Consume();
  }
  if (digits == 0) return std::nullopt;
  WrittenWords number(
      IntegralShape{
          .width = BitsPerDigit(radix) * digits,
          .signedness = Signedness::kUnsigned,
          .domain = StateDomain::kFourState});
  FromDigits(number.MutableView(), radix, run);
  return number;
}

// Standard scanf `%s`: skip leading whitespace, then read non-whitespace
// chars until whitespace or EOF.
[[nodiscard]] auto ReadString(ScanInput& src, std::size_t max_width)
    -> std::optional<std::string> {
  SkipSourceWhitespace(src);
  std::string buf;
  while (true) {
    if (max_width != 0 && buf.size() >= max_width) {
      break;
    }
    const int ch = src.Peek();
    if (ch == kNoByte || src.IsWhitespace(ch)) {
      break;
    }
    buf.push_back(static_cast<char>(ch));
    src.Consume();
  }
  if (buf.empty()) return std::nullopt;
  return buf;
}

// Standard scanf `%c`: no whitespace skip, one byte. The scanf `%5c`
// extension (read N bytes into a char array) needs a string-slot output
// shape, which is a separate feature; reject it here so the gap stays
// visible.
[[nodiscard]] auto ReadChar(ScanInput& src, std::size_t max_width)
    -> std::optional<unsigned char> {
  if (max_width > 1U) {
    throw SimulationError(
        "a maximum field width on a '$sscanf' or '$fscanf' '%c' conversion is "
        "not yet supported");
  }
  const int ch = src.Consume();
  if (ch == kNoByte) return std::nullopt;
  return static_cast<unsigned char>(ch & 0xFF);
}

void WriteChar(unsigned char ch, const IntegralView& dest) {
  FromInt(dest, static_cast<std::int64_t>(ch));
}

[[nodiscard]] auto ScanFromSource(
    ScanInput& src, std::string_view fmt, std::span<const ScanTarget> targets)
    -> std::int32_t {
  std::int32_t items = 0;
  std::size_t target_ix = 0;
  bool first_conversion = true;
  std::size_t fmt_ix = 0;

  while (fmt_ix < fmt.size()) {
    const char fc = fmt[fmt_ix];

    if (IsAsciiWhitespace(static_cast<unsigned char>(fc))) {
      SkipSourceWhitespace(src);
      ++fmt_ix;
      continue;
    }

    if (fc != '%') {
      const int ch = src.Peek();
      if (ch == kNoByte) {
        return first_conversion ? -1 : items;
      }
      const int fc_byte = static_cast<unsigned char>(fc);
      if (ch != fc_byte) {
        return items;
      }
      src.Consume();
      ++fmt_ix;
      continue;
    }

    // After '%': optional `*` (assignment suppression), optional decimal
    // max-field-width digits, then the conversion code (LRM 21.3.4.3(c)).
    ++fmt_ix;
    if (fmt_ix >= fmt.size()) {
      throw SimulationError(
          "a '$sscanf' or '$fscanf' format string ends after '%' with no "
          "conversion specifier");
    }

    bool suppress = false;
    if (fmt[fmt_ix] == '*') {
      suppress = true;
      ++fmt_ix;
      if (fmt_ix >= fmt.size()) {
        throw SimulationError(
            "a '$sscanf' or '$fscanf' format string ends after '%*' with no "
            "conversion specifier");
      }
    }

    std::size_t max_width = 0;
    while (fmt_ix < fmt.size() &&
           IsDecDigit(static_cast<unsigned char>(fmt[fmt_ix]))) {
      max_width =
          (max_width * 10) + static_cast<std::size_t>(fmt[fmt_ix] - '0');
      ++fmt_ix;
    }
    if (fmt_ix >= fmt.size()) {
      throw SimulationError(
          "a '$sscanf' or '$fscanf' format string ends inside a conversion "
          "with no specifier");
    }
    const char spec = fmt[fmt_ix];
    ++fmt_ix;

    if (spec == '%') {
      if (suppress || max_width != 0) {
        throw SimulationError(
            "a '$sscanf' or '$fscanf' '%%' takes no assignment suppression or "
            "field width");
      }
      const int ch = src.Peek();
      if (ch == kNoByte) {
        return first_conversion ? -1 : items;
      }
      if (ch != '%') {
        return items;
      }
      src.Consume();
      continue;
    }

    if (!suppress && target_ix >= targets.size()) {
      throw SimulationError(
          "a '$sscanf' or '$fscanf' format string has more conversions that "
          "assign than output arguments");
    }

    // White space leading a field is ignored for every conversion but %c
    // (LRM 21.3.4.3).
    const auto read_number = [&](NumberBase base) {
      SkipSourceWhitespace(src);
      std::optional<ScanField> parsed = ReadNumberField(src, base, max_width);
      if (parsed.has_value() && !suppress) {
        StoreField(
            *parsed, RequireIntegralTarget(
                         targets[target_ix], std::string_view(&spec, 1)));
      }
      return parsed.has_value();
    };
    bool ok = false;
    switch (spec) {
      case 'd':
        ok = read_number(NumberBase::kDecimal);
        break;
      case 'h':
      case 'x':
        ok = read_number(NumberBase::kHexadecimal);
        break;
      case 'b':
        ok = read_number(NumberBase::kBinary);
        break;
      case 'o':
        ok = read_number(NumberBase::kOctal);
        break;
      case 's': {
        if (auto parsed = ReadString(src, max_width); parsed.has_value()) {
          ok = true;
          if (!suppress) {
            auto* dest = RequireStringTarget(targets[target_ix], "s");
            *dest = value::String(std::move(*parsed));
          }
        }
        break;
      }
      case 'c': {
        if (auto parsed = ReadChar(src, max_width); parsed.has_value()) {
          ok = true;
          if (!suppress) {
            WriteChar(*parsed, RequireIntegralTarget(targets[target_ix], "c"));
          }
        }
        break;
      }
      default:
        throw SimulationError(
            "the '$sscanf' or '$fscanf' conversion specifier '%{}' is not yet "
            "supported",
            spec);
    }

    if (!ok) {
      if (first_conversion && src.Peek() == kNoByte) {
        return -1;
      }
      return items;
    }
    first_conversion = false;
    if (!suppress) {
      ++items;
      ++target_ix;
    }
  }
  return items;
}

}  // namespace

auto ReadNumberField(ScanInput& input, NumberBase base, std::size_t max_width)
    -> std::optional<ScanField> {
  switch (base) {
    case NumberBase::kBinary:
      return ReadDigits(input, max_width, DigitRadix::kBinary);
    case NumberBase::kOctal:
      return ReadDigits(input, max_width, DigitRadix::kOctal);
    case NumberBase::kDecimal:
      return ReadDecimal(input, max_width);
    case NumberBase::kHexadecimal:
      return ReadDigits(input, max_width, DigitRadix::kHex);
  }
  std::unreachable();
}

// LRM 21.3.4.3 Table 21-7 `%e`, `%f`, `%g`: an optional sign, a run of decimal
// digits holding at most one decimal point, then an optional exponent of `e`
// or `E`, an optional sign and a run of decimal digits. As C's scanf reads a
// floating-point field (C17 7.21.6.2), what it took is taken, and a field that
// stops short of a number -- a sign or point with no digit, an exponent with
// none -- is no value.
auto ReadRealField(ScanInput& src, std::size_t max_width)
    -> std::optional<ScanField> {
  std::string run;
  const auto can_take = [&] {
    return max_width == 0 || run.size() < max_width;
  };
  const auto take_if = [&](auto accepts) {
    const int ch = src.Peek();
    if (ch == kNoByte || !can_take() || !accepts(ch)) return false;
    run.push_back(static_cast<char>(ch));
    src.Consume();
    return true;
  };
  const auto is_sign = [](int ch) { return ch == '+' || ch == '-'; };
  const auto take_digits = [&] {
    std::size_t taken = 0;
    while (take_if(IsDecDigit)) ++taken;
    return taken;
  };
  take_if(is_sign);
  std::size_t mantissa = take_digits();
  if (take_if([](int ch) { return ch == '.'; })) {
    mantissa += take_digits();
  }
  if (mantissa == 0) return std::nullopt;
  if (take_if([](int ch) { return ch == 'e' || ch == 'E'; })) {
    take_if(is_sign);
    if (take_digits() == 0) return std::nullopt;
  }
  // The run is a floating-point number in the C locale's form, which `strtod`
  // reads to the nearest double: one past what a double holds is an
  // infinity, as LRM 21.3.4.3 transfers for a real too small for the value,
  // and one nearer zero than any double is the double nearest it.
  const double number = std::strtod(run.c_str(), nullptr);
  return Real{number};
}

auto FilledField(FourStateBit bit) -> ScanField {
  // One signed bit, which a variable of any width takes as its every bit.
  WrittenWords filled(
      IntegralShape{
          .width = 1,
          .signedness = Signedness::kSigned,
          .domain = StateDomain::kFourState});
  FillScalar(filled.MutableView(), bit);
  return filled;
}

void StoreField(const ScanField& field, const IntegralView& out) {
  std::visit(
      Overloaded{
          [&](const WrittenWords& number) { Convert(out, number.View()); },
          [&](const Real& real) { real.RoundInto(out); },
          [&](const String& text) {
            FromBytes(out, std::span<const char>(text.View()));
          },
      },
      field);
}

auto StringScanInput::Peek() -> int {
  if (next_ >= text_.size()) {
    return kNoByte;
  }
  return static_cast<unsigned char>(text_[next_]);
}

auto StringScanInput::Consume() -> int {
  const int byte = Peek();
  if (byte != kNoByte) {
    ++next_;
  }
  return byte;
}

void StringScanInput::Unget(int byte) {
  if (next_ == 0 || static_cast<unsigned char>(text_[next_ - 1]) != byte) {
    throw InternalError(
        "a scan ungot a byte it had not just consumed -- please report this "
        "as a bug");
  }
  --next_;
}

auto ScanInput::IsWhitespace(int byte) const -> bool {
  if (byte == '\0') {
    return null_byte_ == NullByte::kWhiteSpace;
  }
  return IsAsciiWhitespace(byte);
}

namespace detail {

auto ScanImpl(
    ScanInput& input, const value::String& format,
    std::span<const ScanTarget> targets) -> std::int64_t {
  return ScanFromSource(input, format.View(), targets);
}

}  // namespace detail

}  // namespace lyra::value
