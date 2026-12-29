#pragma once

#include <concepts>
#include <cstdint>
#include <functional>
#include <span>
#include <string>
#include <string_view>
#include <variant>

#include "lyra/base/source_location.hpp"
#include "lyra/value/byte_string.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::value {

class AnyValue;
class BitVec;
class String;
class UnmanagedRef;
class ObjectRef;
template <typename Host>
class RealValue;

enum class FormatKind : std::uint8_t {
  kDecimal,
  kHex,
  kBinary,
  kOctal,
  kString,
  kChar,
  kRealDecimal,
  kRealExponential,
  kRealGeneral,
  kAssignmentPattern,
  kTime,
  kUnformattedTwoState,
  kUnformattedFourState,
  kStrength,
};

// One conversion's modifiers. LRM 21.2.1.2 gives a conversion a single modifier
// -- a non-negative field width, or none at all where the conversion has a size
// its operand's type implies -- and fixes everything else about how the field
// is filled. LRM 21.2.1.1 Table 21-2 gives the three real conversions C's full
// formatting capability instead, so `precision` and `zero_pad` describe one of
// those and nothing else. `left_align` describes any conversion with a field,
// where the front end accepts a `-` the standard defines only for a real.
struct FormatSpec {
  FormatKind kind = FormatKind::kDecimal;
  std::int32_t width = -1;
  std::int32_t precision = -1;
  bool zero_pad = false;
  bool left_align = false;
  std::int32_t timeunit_power = 0;

  FormatSpec() = default;

  // Each field arrives as a machine integer, the way every runtime scalar does,
  // and converts to its native field type here.
  FormatSpec(
      std::int64_t kind, std::int64_t width, std::int64_t precision,
      std::int64_t zero_pad, std::int64_t left_align,
      std::int64_t timeunit_power);
};

// LRM 21.2.1.2: a rendering narrower than its field is padded to reach it and
// one wider expands the field rather than being truncated. What fills the field
// are the conversion's own properties -- spaces for a decimal or string value,
// zeros for the other radices -- and it goes on the left. A directive asking
// for justification fills the right with spaces instead, except where the fill
// is a radix's zeros, which are always displayed. `spec.width` is the field
// this rendering is to occupy, which for a conversion sized from its operand's
// type means the caller has resolved that size into the spec first; a width
// still negative asks for no field at all.
[[nodiscard]] auto ApplyFieldWidth(std::string body, const FormatSpec& spec)
    -> std::string;

// LRM 20.4.3 / Table 20-3: the design-wide settings that drive every `%t`. The
// runtime owns one mutable instance (on the Engine); `$timeformat` writes it.
// `units_power` is the display unit as an LRM Table 20-2 power value.
struct TimeFormat {
  std::int8_t units_power = 0;
  std::int32_t precision = 0;
  std::string suffix;
  std::int32_t min_width = 20;

  // How many digits a time in the display unit keeps after its decimal point,
  // writing one (LRM 21.2.1.3) or reading one (LRM 21.3.4.3): none for a
  // precision below zero.
  [[nodiscard]] auto FractionDigits() const -> std::int32_t {
    return precision >= 0 ? precision : 0;
  }
};

struct TimeUnitSpelling {
  std::uint64_t count;
  std::string_view unit;
};

// LRM Table 20-2: a power value maps to one of {1, 10, 100} times a unit
// that cycles s / ms / us / ns / ps / fs every three decades below 1 s. A
// power outside the table is no time unit the language can write.
[[nodiscard]] auto TimeUnitSpellingOf(std::int8_t power) -> TimeUnitSpelling;

// What a print is formatted in, handed to every Formatter::Format, as
// `std::format_context` is: the text written so far, which each formatter
// appends its operand's text to, and the design-wide settings `%t` reads, which
// the spec cannot carry since it is shared across call sites.
struct FormatContext {
  explicit FormatContext(const TimeFormat& time_format)
      : time_format(time_format) {
  }

  std::string out;
  std::reference_wrapper<const TimeFormat> time_format;
};

// Per-type formatter trait. Mirrors `std::formatter<T>` -- each SV type owns
// the knowledge of how to render itself by specializing this template. New
// types add one specialization and touch no central catalog. The primary
// template is intentionally undefined: missing a specialization for a type
// passed to `MakeFormatArg<T>` produces a compile error at the lambda body
// in `MakeFormatArg`, pointing at the missing specialization.
template <typename T>
struct Formatter;

// Type-erased operand passed through the runtime print queue. Mirrors the
// `handle` arm of `std::basic_format_arg`: a borrowing pointer to the
// caller's value plus a function pointer that knows how to dispatch through
// `Formatter<T>` for the underlying type. The arg never owns; the caller
// must hold the underlying value alive for the duration of the print call.
// The same size regardless of the underlying type.
struct FormatArg {
  using FormatFn =
      void (*)(const FormatSpec&, const FormatArg&, FormatContext&);

  // How this operand reads under the conversion it meets. Null where its type
  // defines no reading but the assignment pattern -- an aggregate, for which
  // LRM 21.2.1.6 states the one and the language states no other.
  const void* ptr = nullptr;
  // How wide the integral value `ptr` names is, read as which signedness and
  // holding which states, where the formatter serves every integral type and
  // so is told which it was handed. Unread by a formatter of one type.
  IntegralShape read_as{};
  FormatFn format_fn = nullptr;
  // The text LRM 21.2.1.6 renders this operand as, which only its own type can
  // answer -- the names a structure declares, the name an enumeration declares
  // for the value. Composed where that type was still in hand, and borrowed
  // under the same contract as the value, because a format string the program
  // computes reaches no directive until it is parsed and so neither side knows
  // yet whether a `%p` is coming. Null where the type states nothing the value
  // does not.
  const String* pattern = nullptr;
  // The text LRM 21.2.1.4 writes the operand's strength as, where it is a net,
  // whose value says nothing of its strength. Composed and borrowed as the text
  // above is, and beside it, since a net may be of any integral type. Null
  // where the operand is no net.
  const String* strength = nullptr;

  FormatArg() = default;
  FormatArg(const void* ptr, FormatFn format_fn)
      : ptr(ptr), format_fn(format_fn) {
  }

  // A format string known only at simulation time (LRM 21.3.3) binds each
  // operand to its conversion as the parse walks the string, so the operand
  // reaches the formatter as a bare arg carrying no spec of its own. Building
  // one straight from a value is what lets that path construct its operands the
  // same way the print-item path does. The overload set is closed on the leaf
  // formattable types rather than a single greedy template so a non-formattable
  // operand fails to match cleanly instead of instantiating an undefined
  // `Formatter`.
  template <IntegralValue T>
  explicit FormatArg(const T& value);
  explicit FormatArg(const String& value);
  explicit FormatArg(const UnmanagedRef& value);
  explicit FormatArg(const ObjectRef& value);
  template <typename Host>
  explicit FormatArg(const RealValue<Host>& value);

  // The same operand, carrying the text its type renders it as. An enumeration,
  // a packed structure and a packed union are each an integral value under
  // every other conversion, so the operand keeps its value beside the text.
  template <IntegralValue T>
  [[nodiscard]] static auto Patterned(const T& value, const String& pattern)
      -> FormatArg;

  // An operand that reads only as the text its type renders it as, every other
  // conversion being one the language leaves undefined for it and this refuses
  // -- the same shape a handle already takes, whose one defined conversion is
  // the assignment pattern too.
  [[nodiscard]] static auto Rendered(const String& pattern) -> FormatArg;

  // An unpacked array of bytes, whose stream is `run`, its characters in order.
  // It reads as them under the string conversion (LRM 21.2.1.7) and as the text
  // its type renders it as under the assignment pattern (LRM 21.2.1.6).
  [[nodiscard]] static auto Characters(const BitVec& run, const String& pattern)
      -> FormatArg;

  // An unpacked structure or union. Under %u and %z it reads as `members`, the
  // integral value whose unformatted form is its members' (LRM 21.2.1.1), and
  // under the assignment pattern as `pattern`. The language defines no other
  // conversion for it, and this refuses every other. Where not
  // `every_member_read`, a tagged union on the way held another member than its
  // first, so %u and %z raise the mismatch reading that member raises.
  template <IntegralValue T>
  [[nodiscard]] static auto Record(
      const T& members, bool every_member_read, const String& pattern)
      -> FormatArg;

  // `arg`, a net's value, carrying the text of the net's strength besides.
  [[nodiscard]] static auto OfNet(const FormatArg& arg, const String& strength)
      -> FormatArg;

  // An empty argument, which has no value and reads as one space under every
  // conversion (LRM 21.2.1).
  [[nodiscard]] static auto Empty() -> FormatArg;
};

// Whether `kind` writes a value without formatting rather than as text (LRM
// 21.2.1.1 `%u`, `%z`).
[[nodiscard]] auto WritesUnformattedData(FormatKind kind) -> bool;

// Refuses every conversion but the unformatted ones, which with the assignment
// pattern are all the language defines for an unpacked structure or union. The
// assignment pattern never reaches a format function, being the operand's own
// text.
void RequireUnformattedConversion(FormatKind kind);

// Refuses `kind` for an unpacked structure or union a member of which a tagged
// union's tag kept from being read: as the conversion above refuses it, or,
// under an unformatted conversion, as reading the member does (LRM 11.9).
[[noreturn]] void RefuseUnreadMembers(FormatKind kind);

// Build a FormatArg that borrows `value`, which must outlive every use of the
// returned arg. A program builds one over a reference it states, to storage or
// to a value it keeps until the print that reads the arg is done.
template <typename T>
[[nodiscard]] auto MakeFormatArg(const T& value) -> FormatArg {
  return FormatArg{
      &value,
      [](const FormatSpec& spec, const FormatArg& arg, FormatContext& ctx) {
        Formatter<T>::Format(spec, *static_cast<const T*>(arg.ptr), ctx);
      }};
}

template <IntegralValue T>
FormatArg::FormatArg(const T& value) : FormatArg(MakeFormatArg(value)) {
}
inline FormatArg::FormatArg(const String& value)
    : FormatArg(MakeFormatArg(value)) {
}
inline FormatArg::FormatArg(const UnmanagedRef& value)
    : FormatArg(MakeFormatArg(value)) {
}
inline FormatArg::FormatArg(const ObjectRef& value)
    : FormatArg(MakeFormatArg(value)) {
}
template <IntegralValue T>
auto FormatArg::Patterned(const T& value, const String& pattern) -> FormatArg {
  FormatArg arg = MakeFormatArg(value);
  arg.pattern = &pattern;
  return arg;
}
template <IntegralValue T>
auto FormatArg::Record(
    const T& members, bool every_member_read, const String& pattern)
    -> FormatArg {
  const FormatFn read = [](const FormatSpec& spec, const FormatArg& arg,
                           FormatContext& ctx) {
    RequireUnformattedConversion(spec.kind);
    Formatter<T>::Format(spec, *static_cast<const T*>(arg.ptr), ctx);
  };
  const FormatFn unread = [](const FormatSpec& spec, const FormatArg&,
                             FormatContext&) {
    RefuseUnreadMembers(spec.kind);
  };
  FormatArg arg{&members, every_member_read ? read : unread};
  arg.pattern = &pattern;
  return arg;
}
inline auto FormatArg::Characters(const BitVec& run, const String& pattern)
    -> FormatArg {
  FormatArg arg = MakeFormatArg(run);
  arg.pattern = &pattern;
  return arg;
}
inline auto FormatArg::Rendered(const String& pattern) -> FormatArg {
  FormatArg arg;
  arg.pattern = &pattern;
  return arg;
}
inline auto FormatArg::OfNet(const FormatArg& arg, const String& strength)
    -> FormatArg {
  FormatArg net = arg;
  net.strength = &strength;
  return net;
}
inline auto FormatArg::Empty() -> FormatArg {
  return FormatArg{
      nullptr, [](const FormatSpec&, const FormatArg&, FormatContext& ctx) {
        ctx.out.push_back(' ');
      }};
}
template <typename Host>
FormatArg::FormatArg(const RealValue<Host>& value)
    : FormatArg(MakeFormatArg(value)) {
}

// Drive the type-erased dispatch, appending the operand's text to `ctx.out`.
// The runtime print loop calls this once per `PrintValueItem`. Equivalent to
// `std::format_to` for a single arg slot.
void Format(const FormatSpec& spec, FormatArg arg, FormatContext& ctx);

// An integral operand's text under `spec`, by code compiled once for every
// integral type. `time_format` is read by `%t` alone.
[[nodiscard]] auto FormatIntegralOperand(
    const FormatSpec& spec, const ConstIntegralView& value,
    const TimeFormat* time_format) -> std::string;

// Specializations for the closed leaf set. Each is declared here so a caller
// building a format_fn for `T` has the declaration at instantiation time,
// wherever the definition is.
template <std::uint64_t kWidth, Signedness kSignedness, StateDomain kDomain>
struct Formatter<Integral<kWidth, kSignedness, kDomain>> {
  static void Format(
      const FormatSpec& spec,
      const Integral<kWidth, kSignedness, kDomain>& value, FormatContext& ctx) {
    ctx.out.append(FormatIntegralOperand(
        spec, value.AsWords().View(), &ctx.time_format.get()));
  }
};

template <>
struct Formatter<String> {
  static void Format(
      const FormatSpec& spec, const String& value, FormatContext& ctx);
};

// The bytes of an unpacked array of them, the first most significant, which the
// string conversion prints as it does a packed value holding them (LRM
// 21.2.1.7).
template <>
struct Formatter<BitVec> {
  static void Format(
      const FormatSpec& spec, const BitVec& value, FormatContext& ctx);
};

// The index of an entry of an associative array declared with a wildcard index
// type, which an assignment pattern prints ahead of the entry (LRM 21.2.1.6):
// the unsigned number it names its entry by, whatever type it was written in
// (LRM 7.8.1). No other conversion reaches one.
template <>
struct Formatter<AnyValue> {
  static void Format(
      const FormatSpec& spec, const AnyValue& value, FormatContext& ctx);
};

// LRM 21.2.1.6: a chandle, a class handle, an interface class handle, an event
// and a virtual interface each print in an implementation-dependent format,
// except that a handle naming nothing prints the word `null`. The clause fixes
// a spelling for that one conversion and the language defines the handle under
// no other, so these answer the assignment pattern and refuse the rest. What
// the text stands for is which object the handle names, and the address is how
// that is spelled, so two handles naming one object print alike and no two
// objects share a text.
template <>
struct Formatter<UnmanagedRef> {
  static void Format(
      const FormatSpec& spec, const UnmanagedRef& value, FormatContext& ctx);
};

template <>
struct Formatter<ObjectRef> {
  static void Format(
      const FormatSpec& spec, const ObjectRef& value, FormatContext& ctx);
};

template <>
struct Formatter<RealValue<double>> {
  static void Format(
      const FormatSpec& spec, const RealValue<double>& value,
      FormatContext& ctx);
};

template <>
struct Formatter<RealValue<float>> {
  static void Format(
      const FormatSpec& spec, const RealValue<float>& value,
      FormatContext& ctx);
};

// Characters a print writes as they are, borrowed from a literal that outlives
// every print, a zero one included.
struct PrintLiteralItem {
  const char* data = nullptr;
  std::uint32_t size = 0;
};

struct PrintValueItem {
  FormatSpec spec;
  FormatArg arg;

  // The overload set is closed on the leaf formattable types rather than a
  // single greedy template so a non-formattable operand fails to match cleanly
  // instead of instantiating an undefined `Formatter`. Each takes its operand
  // by reference and borrows it, as `MakeFormatArg` does.
  template <IntegralValue T>
  PrintValueItem(const T& value, FormatSpec spec)
      : spec(spec), arg(MakeFormatArg(value)) {
  }
  // An operand already made into the dispatch it is formatted through.
  PrintValueItem(FormatArg arg, FormatSpec spec) : spec(spec), arg(arg) {
  }
  PrintValueItem(const String& value, FormatSpec spec)
      : spec(spec), arg(MakeFormatArg(value)) {
  }
  PrintValueItem(const BitVec& value, FormatSpec spec)
      : spec(spec), arg(MakeFormatArg(value)) {
  }
  PrintValueItem(const AnyValue& value, FormatSpec spec)
      : spec(spec), arg(MakeFormatArg(value)) {
  }
  PrintValueItem(const UnmanagedRef& value, FormatSpec spec)
      : spec(spec), arg(MakeFormatArg(value)) {
  }
  PrintValueItem(const ObjectRef& value, FormatSpec spec)
      : spec(spec), arg(MakeFormatArg(value)) {
  }
  template <typename Host>
  PrintValueItem(const RealValue<Host>& value, FormatSpec spec)
      : spec(spec), arg(MakeFormatArg(value)) {
  }
};

// One piece of what a print writes (LRM 21.2.1): a value and the specification
// it is formatted by, or text written as it is. Constructed over the value, and
// made from text by `Text`, so which of the two an item is never depends on how
// many operands it was handed.
class PrintItem {
 public:
  template <typename T>
    requires std::constructible_from<PrintValueItem, const T&, FormatSpec>
  PrintItem(const T& value, FormatSpec spec)
      : form_(PrintValueItem(value, spec)) {
  }

  // The `length` characters a literal writes from `text`, a zero one included
  // (LRM 21.2.1, 5.9.1), borrowed for as long as the literal lasts.
  [[nodiscard]] static auto Text(const char* text, std::uint64_t length)
      -> PrintItem;

  [[nodiscard]] auto Form() const
      -> const std::variant<PrintLiteralItem, PrintValueItem>& {
    return form_;
  }

 private:
  explicit PrintItem(PrintLiteralItem text) : form_(text) {
  }

  std::variant<PrintLiteralItem, PrintValueItem> form_;
};

// Walks the print items into the text they write per their FormatSpec,
// appending literal items verbatim and formatting each value item through the
// per-arg Format overload. The text keeps every character a literal writes, a
// zero one included, and where it goes decides what of it is kept (LRM 21.3.3).
// `time_format` supplies the `$timeformat` display state `%t` reads (LRM 20.4.3
// / 21.2.1); the caller threads it from the engine, so this step holds no
// engine state.
[[nodiscard]] auto Format(
    std::span<const PrintItem> items, const TimeFormat& time_format,
    base::SourceLocation at) -> ByteString;

// Formats against a format string whose value is known only at simulation time
// (LRM 21.3.3 permits a non-constant format_string). The directives are parsed
// here and each one takes the next operand in turn, which is the whole
// difference from the walk above: there the directives are already parsed and
// each operand already carries its spec. `scope_path` is the hierarchical name
// a `%m` directive renders (LRM 21.2.1.5), `library_binding` the library and
// cell a `%l` directive renders (LRM 33.7), and `timeunit_power` scales a `%t`
// against the calling scope's time unit (LRM 21.2.1.3) -- all three are facts
// of the call site, which cannot be read off the format string. Supplying too
// few operands leaves the unsatisfied directives empty and too many ignores the
// excess, so a count mismatch does not stop the simulation (LRM 21.3.3). A
// malformed directive throws.
[[nodiscard]] auto FormatRuntime(
    const String& format, std::span<const FormatArg> args,
    const String& scope_path, const String& library_binding,
    const TimeFormat& time_format, std::int64_t timeunit_power,
    base::SourceLocation at) -> ByteString;

// The string each of the two makes of the text it writes, as a string literal
// assigned to a string variable is, every NUL dropped (LRM 21.3.3, 6.16): what
// `$sformatf` returns, and a piece of an assignment pattern's text. The string
// takes the text over where it is written, as Rust's `format!` writes its
// `String`.
[[nodiscard]] auto FormatAsString(
    std::span<const PrintItem> items, const TimeFormat& time_format,
    base::SourceLocation at) -> String;
[[nodiscard]] auto FormatRuntimeAsString(
    const String& format, std::span<const FormatArg> args,
    const String& scope_path, const String& library_binding,
    const TimeFormat& time_format, std::int64_t timeunit_power,
    base::SourceLocation at) -> String;

}  // namespace lyra::value
