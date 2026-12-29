#include "lyra/value/scan.hpp"

#include <algorithm>
#include <array>
#include <cctype>
#include <cstddef>
#include <cstdint>
#include <cstdlib>
#include <cstring>
#include <format>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <utility>
#include <variant>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/simulation_error.hpp"
#include "lyra/value/bit_vec.hpp"
#include "lyra/value/byte_string.hpp"
#include "lyra/value/format.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/integral_format.hpp"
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

// What a scan reads of the place its call is written, which no format states:
// the hierarchical name a `%m` answers (LRM 21.2.1.5), and the `$timeformat`
// and the scope's time unit a `%t` reads its number against (LRM 20.4.3).
struct ScanCallSite {
  std::string_view scope_path;
  const TimeFormat* time_format;
  std::int32_t timeunit_power;
};

void SkipSourceWhitespace(ScanInput& src) {
  while (true) {
    const int ch = src.Peek();
    if (ch == kNoByte || !src.IsWhitespace(ch)) {
      return;
    }
    src.Consume();
  }
}

// An unsigned number of `width` bits, zero until it is written: what a
// character's code, a strength's value or binary data is read into.
[[nodiscard]] auto UnsignedNumber(std::uint64_t width, StateDomain domain)
    -> WrittenWords {
  return WrittenWords(
      IntegralShape{
          .width = width,
          .signedness = Signedness::kUnsigned,
          .domain = domain});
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

// LRM 21.3.4.3 Table 21-7 `%s`: a sequence of characters that are not white
// space.
[[nodiscard]] auto ReadString(ScanInput& src, std::size_t max_width)
    -> std::optional<ScanField> {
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
  return ByteString(std::move(buf));
}

// LRM 21.3.4.3 Table 21-7 `%c`: a single character, white space included,
// whose 8-bit code is the value. The field is one character, so a width,
// which only bounds a field, leaves it one.
[[nodiscard]] auto ReadChar(ScanInput& src) -> std::optional<ScanField> {
  const int ch = src.Consume();
  if (ch == kNoByte) return std::nullopt;
  return Character{.code = static_cast<unsigned char>(ch)};
}

// The 8-bit number a character's code is.
[[nodiscard]] auto CodeOf(Character character) -> WrittenWords {
  constexpr std::uint64_t kCharacterBits = 8;
  WrittenWords code = UnsignedNumber(kCharacterBits, StateDomain::kTwoState);
  FromInt(code.MutableView(), std::int64_t{character.code});
  return code;
}

// LRM 21.3.4.3 Table 21-7 `%e`, `%f`, `%g`, `%t`: an optional sign, a run of
// decimal digits holding at most one decimal point, then an optional exponent
// of `e` or `E`, an optional sign and a run of decimal digits. As C's scanf
// reads a floating-point field (C17 7.21.6.2), what it took is taken, and a
// field that stops short of a number -- a sign or point with no digit, an
// exponent with none -- is no value.
[[nodiscard]] auto ReadFloatingText(ScanInput& src, std::size_t max_width)
    -> std::optional<std::string> {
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
  return run;
}

// A floating-point field's text as its digits and the power of ten they are
// scaled by, the sign leading the digits where it is negative: what moving its
// decimal point exactly works on.
struct DecimalText {
  std::string digits;
  std::int32_t exponent = 0;
};

auto DecimalTextOf(std::string_view text) -> DecimalText {
  DecimalText decimal;
  std::size_t at = 0;
  if (text[at] == '+' || text[at] == '-') {
    if (text[at] == '-') decimal.digits.push_back('-');
    ++at;
  }
  std::int32_t fraction_digits = 0;
  bool after_point = false;
  for (; at < text.size() && text[at] != 'e' && text[at] != 'E'; ++at) {
    if (text[at] == '.') {
      after_point = true;
      continue;
    }
    decimal.digits.push_back(text[at]);
    fraction_digits += after_point ? 1 : 0;
  }
  // An exponent past what any double reaches decides nothing more, so it is
  // held within a bound that keeps the digits' every position in reach.
  const auto bound = static_cast<std::int64_t>(text.size()) + 4096;
  std::int64_t exponent = 0;
  if (at < text.size()) {
    ++at;
    const bool negative = text[at] == '-';
    if (text[at] == '+' || text[at] == '-') ++at;
    for (; at < text.size(); ++at) {
      exponent = std::min(bound, (exponent * 10) + (text[at] - '0'));
    }
    exponent = negative ? -exponent : exponent;
  }
  decimal.exponent = static_cast<std::int32_t>(exponent - fraction_digits);
  return decimal;
}

// LRM 21.3.4.3 Table 21-7 `%t`: a floating-point number of the `$timeformat`
// unit, rounded to the `$timeformat` precision and then counted in the time
// unit of the scope the call is written in. Both steps are exact on the
// digits, so 10.345 at a precision of two is 10.35, a tie rounding away from
// zero, as the clause's own example reads it.
[[nodiscard]] auto ReadTimeField(
    ScanInput& src, std::size_t max_width, const ScanCallSite& site)
    -> std::optional<ScanField> {
  const std::optional<std::string> text = ReadFloatingText(src, max_width);
  if (!text.has_value()) return std::nullopt;
  const DecimalText decimal = DecimalTextOf(*text);
  const TimeFormat& format = *site.time_format;
  const std::string rounded = ShiftDecimalPoint(
      decimal.digits, decimal.exponent, format.FractionDigits(),
      RoundingMode::kNearestTiesToAway);
  const std::string counted =
      std::format("{}e{}", rounded, format.units_power - site.timeunit_power);
  return Real{std::strtod(counted.c_str(), nullptr)};
}

// LRM 21.2.1.4: what the two strength characters of a `%v` field are, where
// they are a mnemonic of Table 21-4 or two decimal digits each naming a level.
enum class StrengthForm : std::uint8_t {
  kDriveOrCharge,
  kHighImpedance,
  kRangeOfLevels,
};

auto StrengthFormOf(int first, int second) -> std::optional<StrengthForm> {
  const auto is_level = [](int ch) { return ch >= '0' && ch <= '7'; };
  if (is_level(first) && is_level(second)) {
    return StrengthForm::kRangeOfLevels;
  }
  constexpr std::array<std::string_view, 7> kDriveOrCharge = {
      "Su", "St", "Pu", "La", "We", "Me", "Sm"};
  const std::array<char, 2> written = {
      static_cast<char>(first), static_cast<char>(second)};
  const std::string_view mnemonic(written.data(), written.size());
  if (mnemonic == "Hi") return StrengthForm::kHighImpedance;
  if (std::ranges::find(kDriveOrCharge, mnemonic) != kDriveOrCharge.end()) {
    return StrengthForm::kDriveOrCharge;
  }
  return std::nullopt;
}

// Whether a strength's first character can open a `%v` field, so a character
// that cannot is left unread.
auto OpensStrength(int ch) -> bool {
  return (ch >= '0' && ch <= '7') ||
         std::string_view("SPLWMH").find(static_cast<char>(ch)) !=
             std::string_view::npos;
}

// The value a strength's third character names, as the 4-state value a
// variable takes of it: L and H each name a value that may be high impedance,
// which no single 4-state value is, and so read as x. A value the strength
// before it cannot carry -- high impedance at any strength but `Hi`, a known
// value at `Hi`, L or H after two digits -- is none.
auto StrengthValueOf(StrengthForm form, int ch) -> std::optional<FourStateBit> {
  const auto driven = [](int value) -> std::optional<FourStateBit> {
    switch (value) {
      case '0':
        return FourStateBit::kZero;
      case '1':
        return FourStateBit::kOne;
      case 'X':
        return FourStateBit::kUnknown;
      default:
        return std::nullopt;
    }
  };
  switch (form) {
    case StrengthForm::kHighImpedance:
      if (ch == 'Z') return FourStateBit::kHighImpedance;
      return std::nullopt;
    case StrengthForm::kRangeOfLevels:
      return driven(ch);
    case StrengthForm::kDriveOrCharge:
      if (ch == 'L' || ch == 'H') return FourStateBit::kUnknown;
      return driven(ch);
  }
  std::unreachable();
}

// LRM 21.3.4.3 Table 21-7 `%v`: the three characters of a strength (LRM
// 21.2.1.4), read as the one-bit 4-state value they name (LRM 21.3.4.3: "if
// assigned to integral variables, the values are converted to the 4-value
// equivalent"). The field is three characters, so a width below three leaves
// none to match.
[[nodiscard]] auto ReadStrengthField(ScanInput& src, std::size_t max_width)
    -> std::optional<ScanField> {
  constexpr std::size_t kStrengthCharacters = 3;
  if (max_width != 0 && max_width < kStrengthCharacters) return std::nullopt;
  const int first = src.Peek();
  if (first == kNoByte || !OpensStrength(first)) return std::nullopt;
  src.Consume();
  const int second = src.Peek();
  const std::optional<StrengthForm> form =
      second == kNoByte ? std::nullopt : StrengthFormOf(first, second);
  if (!form.has_value()) return std::nullopt;
  src.Consume();
  const int third = src.Peek();
  const std::optional<FourStateBit> bit =
      third == kNoByte ? std::nullopt : StrengthValueOf(*form, third);
  if (!bit.has_value()) return std::nullopt;
  src.Consume();
  WrittenWords value = UnsignedNumber(1, StateDomain::kFourState);
  FillScalar(value.MutableView(), *bit);
  return value;
}

// What `%u` and `%z` read (LRM 21.3.4.3 Table 21-7), in the form they write a
// value of `domain` in. A target is filled, so as many units are read as its
// width needs.
[[nodiscard]] auto ReadUnformatted(
    ScanInput& src, std::uint64_t width, StateDomain domain)
    -> std::optional<ScanField> {
  constexpr std::uint64_t kWordBits = 64;
  const std::uint64_t units = UnformattedUnits(width);
  WrittenWords number = UnsignedNumber(units * kUnformattedUnitBits, domain);
  const IntegralView planes = number.MutableView();
  const auto read_unit = [&](std::span<std::uint64_t> plane,
                             std::uint64_t unit) {
    std::array<unsigned char, sizeof(std::uint32_t)> bytes{};
    for (unsigned char& byte : bytes) {
      const int ch = src.Consume();
      if (ch == kNoByte) return false;
      byte = static_cast<unsigned char>(ch);
    }
    std::uint32_t read = 0;
    std::memcpy(&read, bytes.data(), bytes.size());
    const std::uint64_t at = unit * kUnformattedUnitBits;
    plane[static_cast<std::size_t>(at / kWordBits)] |= std::uint64_t{read}
                                                       << (at % kWordBits);
    return true;
  };
  for (std::uint64_t unit = 0; unit < units; ++unit) {
    if (!read_unit(planes.value, unit)) return std::nullopt;
    if (domain == StateDomain::kFourState && !read_unit(planes.unknown, unit)) {
      return std::nullopt;
    }
  }
  return number;
}

[[nodiscard]] auto FieldAsText(const ScanField& field) -> String {
  return std::visit(
      Overloaded{
          [](const WrittenWords&) -> String {
            throw SimulationError(
                "the number read does not convert to a string");
          },
          [](const Real&) -> String {
            throw SimulationError(
                "the real number read does not convert to a string");
          },
          // A string holds no NUL, which input read under `$fscanf` may (LRM
          // 6.16).
          [](const ByteString& text) { return String::FromLiteralText(text); },
          [](Character character) {
            return String::FromIntegral(CodeOf(character).View());
          },
      },
      field);
}

// The run of bits an unpacked array of bytes takes what a conversion read as,
// every byte of the text kept, a zero one included (LRM 5.9).
[[nodiscard]] auto FieldAsRun(const ScanField& field) -> BitVec {
  return std::visit(
      Overloaded{
          [](const WrittenWords&) -> BitVec {
            throw SimulationError(
                "the number read does not convert to an array of bytes");
          },
          [](const Real&) -> BitVec {
            throw SimulationError(
                "the real number read does not convert to an array of bytes");
          },
          [](const ByteString& text) { return text.ToBitVec(); },
          [](Character character) {
            return ByteString(std::string(1, static_cast<char>(character.code)))
                .ToBitVec();
          },
      },
      field);
}

template <typename R>
[[nodiscard]] auto FieldAsReal(const ScanField& field) -> R {
  return std::visit(
      Overloaded{
          [](const WrittenWords& number) {
            return R::ConvertFromIntegral(number.View());
          },
          [](const Real& real) { return Convert<R>(real); },
          [](const ByteString&) -> R {
            throw SimulationError(
                "the text read does not convert to a real number");
          },
          [](Character character) {
            return R::ConvertFromIntegral(CodeOf(character).View());
          },
      },
      field);
}

void StoreIntoIntegral(const ScanField& field, const IntegralView& out) {
  std::visit(
      Overloaded{
          [&](const WrittenWords& number) { Convert(out, number.View()); },
          [&](const Real& real) { real.RoundInto(out); },
          [&](const ByteString& text) {
            FromBytes(out, std::span<const char>(text.View()));
          },
          [&](Character character) { Convert(out, CodeOf(character).View()); },
      },
      field);
}

// The width of the integral variable an unformatted conversion fills; that
// width is how much it reads, so a target of any other kind gives it nothing to
// read.
[[nodiscard]] auto UnformattedWidthOf(const ScanTarget& target, char spec)
    -> std::uint64_t {
  const auto* integral = std::get_if<IntegralPlace>(&target);
  if (integral == nullptr) {
    throw SimulationError(
        "'%{}' reads binary data, which only an integral variable takes", spec);
  }
  return integral->shape.width;
}

[[nodiscard]] auto ScanFromSource(
    ScanInput& src, std::string_view fmt, const ScanCallSite& site,
    std::span<const ScanTarget> targets) -> ScanCount {
  std::int64_t items = 0;
  std::size_t target_ix = 0;
  bool first_conversion = true;
  std::size_t fmt_ix = 0;

  while (fmt_ix < fmt.size()) {
    const char fc = fmt[fmt_ix];

    if (src.IsWhitespace(static_cast<unsigned char>(fc))) {
      SkipSourceWhitespace(src);
      ++fmt_ix;
      continue;
    }

    if (fc != '%') {
      const int ch = src.Peek();
      if (ch == kNoByte) {
        return {
            .items = first_conversion ? -1 : items,
            .outputs_written = target_ix};
      }
      const int fc_byte = static_cast<unsigned char>(fc);
      if (ch != fc_byte) {
        return {.items = items, .outputs_written = target_ix};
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
        return {
            .items = first_conversion ? -1 : items,
            .outputs_written = target_ix};
      }
      if (ch != '%') {
        return {.items = items, .outputs_written = target_ix};
      }
      src.Consume();
      continue;
    }

    if (!suppress && target_ix >= targets.size()) {
      throw SimulationError(
          "a '$sscanf' or '$fscanf' format string has more conversions that "
          "assign than output arguments");
    }

    // The clause names an upper-case letter for the integer and string
    // conversions and leaves a letter it does not list to the tool, so every
    // letter is read in either case, as the display tasks write them (LRM
    // 21.3.4.3, 21.2.1).
    const auto letter =
        static_cast<char>(std::tolower(static_cast<unsigned char>(spec)));
    // An unformatted conversion reads as much as its variable holds, so a
    // width bounding its field would contradict it, and a suppressed one has
    // no variable to say how much it reads.
    const bool unformatted = letter == 'u' || letter == 'z';
    if (unformatted && max_width != 0) {
      throw SimulationError(
          "a field width on a '%{}' conversion has no meaning", spec);
    }
    if (unformatted && suppress) {
      throw SimulationError(
          "'%*{}' names no variable to read the size of", spec);
    }

    // White space leading a field is ignored for every conversion but %c
    // (LRM 21.3.4.3), and unformatted data and `%m` have no field of
    // characters.
    if (letter != 'c' && letter != 'm' && !unformatted) {
      SkipSourceWhitespace(src);
    }
    const std::size_t read_before_field = src.CharsRead();
    const std::optional<ScanField> field = [&]() -> std::optional<ScanField> {
      switch (letter) {
        case 'd':
          return ReadNumberField(src, NumberBase::kDecimal, max_width);
        case 'h':
        case 'x':
          return ReadNumberField(src, NumberBase::kHexadecimal, max_width);
        case 'b':
          return ReadNumberField(src, NumberBase::kBinary, max_width);
        case 'o':
          return ReadNumberField(src, NumberBase::kOctal, max_width);
        case 'e':
        case 'f':
        case 'g':
          return ReadRealField(src, max_width);
        case 't':
          return ReadTimeField(src, max_width, site);
        case 'v':
          return ReadStrengthField(src, max_width);
        case 'c':
          return ReadChar(src);
        case 's':
          return ReadString(src, max_width);
        case 'm':
          return ByteString(std::string(site.scope_path));
        case 'u':
          return ReadUnformatted(
              src, UnformattedWidthOf(targets[target_ix], spec),
              StateDomain::kTwoState);
        case 'z':
          return ReadUnformatted(
              src, UnformattedWidthOf(targets[target_ix], spec),
              StateDomain::kFourState);
        default:
          throw SimulationError(
              "'%{}' is not a conversion of '$sscanf' or '$fscanf'", spec);
      }
    }();

    // The input ending before any character of the field was read is an input
    // failure, and ending inside one is a matching failure, as a character the
    // field does not take is (LRM 21.3.4.3).
    if (!field.has_value()) {
      const bool input_failure =
          src.CharsRead() == read_before_field && src.Peek() == kNoByte;
      return {
          .items = first_conversion && input_failure ? -1 : items,
          .outputs_written = target_ix};
    }
    // `%m` reads no input item, so it is neither counted nor a conversion the
    // input could end before, as C's `%n` is neither (C17 7.21.6.2).
    if (letter != 'm') {
      first_conversion = false;
    }
    if (!suppress) {
      StoreField(*field, targets[target_ix]);
      items += letter == 'm' ? 0 : 1;
      ++target_ix;
    }
  }
  return {.items = items, .outputs_written = target_ix};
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

auto ReadRealField(ScanInput& input, std::size_t max_width)
    -> std::optional<ScanField> {
  const std::optional<std::string> text = ReadFloatingText(input, max_width);
  if (!text.has_value()) return std::nullopt;
  // The run is a floating-point number in the C locale's form, which `strtod`
  // reads to the nearest double: one past what a double holds is an
  // infinity, as LRM 21.3.4.3 transfers for a real too small for the value,
  // and one nearer zero than any double is the double nearest it.
  return Real{std::strtod(text->c_str(), nullptr)};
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

void StoreField(const ScanField& field, const ScanTarget& target) {
  std::visit(
      Overloaded{
          [&](const IntegralPlace& out) {
            ScopedWordsWrite words(out.at, out.shape);
            StoreIntoIntegral(field, words.MutableView());
          },
          [&](Real* out) { *out = FieldAsReal<Real>(field); },
          [&](ShortReal* out) { *out = FieldAsReal<ShortReal>(field); },
          [&](String* out) { *out = FieldAsText(field); },
          [&](BitVec* out) { *out = FieldAsRun(field); },
      },
      target);
}

auto StringScanInput::Peek() -> int {
  if (next_ >= text_.size()) {
    return kNoByte;
  }
  return static_cast<unsigned char>(text_[next_]);
}

auto StringScanInput::ConsumeByte() -> int {
  const int byte = Peek();
  if (byte != kNoByte) {
    ++next_;
  }
  return byte;
}

void StringScanInput::UngetByte(int byte) {
  if (next_ == 0 || static_cast<unsigned char>(text_[next_ - 1]) != byte) {
    throw InternalError("a scan ungot a byte it had not just consumed");
  }
  --next_;
}

auto ScanInput::Consume() -> int {
  const int byte = ConsumeByte();
  if (byte != kNoByte) {
    ++chars_read_;
  }
  return byte;
}

void ScanInput::Unget(int byte) {
  UngetByte(byte);
  --chars_read_;
}

auto ScanInput::IsWhitespace(int byte) const -> bool {
  if (byte == '\0') {
    return null_byte_ == NullByte::kWhiteSpace;
  }
  return IsAsciiWhitespace(byte);
}

namespace detail {

auto ScanImpl(
    ScanInput& input, const ByteString& format, const String& scope_path,
    const TimeFormat& time_format, std::int64_t timeunit_power,
    std::span<const ScanTarget> targets) -> ScanCount {
  return ScanFromSource(
      input, format.View(),
      ScanCallSite{
          .scope_path = scope_path.View(),
          .time_format = &time_format,
          .timeunit_power = static_cast<std::int32_t>(timeunit_power)},
      targets);
}

}  // namespace detail

}  // namespace lyra::value
