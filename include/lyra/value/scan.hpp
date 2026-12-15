#pragma once

#include <array>
#include <concepts>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <string_view>
#include <tuple>
#include <utility>
#include <variant>

#include "lyra/base/source_location.hpp"
#include "lyra/value/bit_vec.hpp"
#include "lyra/value/byte_string.hpp"
#include "lyra/value/format.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/real.hpp"
#include "lyra/value/string.hpp"
#include "lyra/value/tuple.hpp"

namespace lyra::value {

// Where a converted field is stored (LRM 21.3.4.3, 21.6): an integral value
// written in place at the width its view states, a real of either precision,
// a string, or the run of bits an unpacked array of bytes takes text as, its
// characters in order (LRM 5.9, 6.24.3).
using ScanTarget =
    std::variant<IntegralView, Real*, ShortReal*, String*, BitVec*>;

// The single character `%c` reads, "whose 8-bit ASCII value is returned" (LRM
// 21.3.4.3): an integral or a real variable takes it as that 8-bit number, a
// string as the character itself, which is what casting that number to a
// string gives (LRM 6.16), and an array of bytes as one element holding it.
struct Character {
  unsigned char code;
};

// What one conversion reads from its field (LRM 21.3.4.3 Table 21-7, 21.6): a
// number, as many bits wide as its digits need and signed where its digits are
// decimal, so it reaches a variable of another width as a number of that sign
// does; a real number; text, whatever bytes the field held; or a character.
using ScanField = std::variant<WrittenWords, Real, ByteString, Character>;

// LRM 21.3.4.3(a): a null character counts as white space -- and so separates
// input fields -- under `$sscanf` alone. Every other scan source delimits on
// the ASCII white-space set only, and a null character is ordinary input.
enum class NullByte : std::uint8_t { kOrdinary, kWhiteSpace };

// The bytes a scan reads, taken one at a time from where the input stands. A
// scan looks at most one byte past what it has accepted and ungets at most the
// one it consumed last, so whatever it does not accept is still the input's
// next byte when the scan returns (LRM 21.3.4.3, "the offending input character
// is left unread"). Which bytes separate input fields is the scan form's, and
// each form has an input of its own, so the input answers it. The input counts
// the bytes it has handed over, so a scan can tell a field the input ended
// before from one it ended inside, which the clause tells apart (LRM
// 21.3.4.3).
class ScanInput {
 public:
  // What `Peek` and `Consume` answer where the input has no more bytes.
  static constexpr int kNoByte = -1;

  explicit ScanInput(NullByte null_byte) : null_byte_(null_byte) {
  }
  ScanInput(const ScanInput&) = delete;
  auto operator=(const ScanInput&) -> ScanInput& = delete;
  ScanInput(ScanInput&&) = delete;
  auto operator=(ScanInput&&) -> ScanInput& = delete;
  virtual ~ScanInput() = default;

  virtual auto Peek() -> int = 0;
  auto Consume() -> int;
  void Unget(int byte);

  // How many bytes have been consumed and not given back.
  [[nodiscard]] auto CharsRead() const -> std::size_t {
    return chars_read_;
  }

  [[nodiscard]] auto IsWhitespace(int byte) const -> bool;

 private:
  virtual auto ConsumeByte() -> int = 0;
  virtual void UngetByte(int byte) = 0;

  NullByte null_byte_;
  std::size_t chars_read_ = 0;
};

// A string read from its first byte, as `$sscanf` reads its source.
class StringScanInput final : public ScanInput {
 public:
  explicit StringScanInput(std::string_view text)
      : ScanInput(NullByte::kWhiteSpace), text_(text) {
  }

  auto Peek() -> int override;

 private:
  auto ConsumeByte() -> int override;
  void UngetByte(int byte) override;

  std::string_view text_;
  std::size_t next_ = 0;
};

// The base a number of Table 21-7 is written in (LRM 21.3.4.3).
enum class NumberBase : std::uint8_t {
  kBinary,
  kOctal,
  kDecimal,
  kHexadecimal
};

// The field a conversion reads from where `input` stands, taking at most
// `max_width` characters where that is not 0 (LRM 21.3.4.3 Table 21-7): a
// number of the characters its base takes, or a floating-point number. None
// where the input holds no such field.
[[nodiscard]] auto ReadNumberField(
    ScanInput& input, NumberBase base, std::size_t max_width)
    -> std::optional<ScanField>;
[[nodiscard]] auto ReadRealField(ScanInput& input, std::size_t max_width)
    -> std::optional<ScanField>;

// A number every bit of which is `bit`, which fills whatever it is stored into:
// `%d` reading a lone x or z (LRM 21.3.4.3), and the 'bx LRM 21.6 stores for a
// field holding a character its conversion does not take.
[[nodiscard]] auto FilledField(FourStateBit bit) -> ScanField;

// A field stored where `target` says, converted as the language converts its
// kind to the target's type: into an integral value a number is kept to the
// value's width (LRM 6.24.1), a real rounded to the nearest integer (LRM
// 6.12.1) and text right-justified (LRM 5.9); into a real a number is the real
// nearest it and a real is converted to the target's precision (LRM 6.12.1);
// into a string text is stored without its NULs, and a character as itself
// (LRM 6.16). A character is its 8-bit code in every other target. A number or
// a real into a string, and text into a real, are conversions the language
// does not have (LRM 6.16), and are refused when the run meets them, since
// only the run knows which conversion a format it computed names.
void StoreField(const ScanField& field, const ScanTarget& target);

// What a scan answers (LRM 21.3.4.3): how many input items it matched and
// assigned, -1 where the input ended before the first conversion; and how many
// of its outputs, from the first, it wrote, which a `%m` writes without
// reading an input item.
struct ScanCount {
  std::int64_t items;
  std::size_t outputs_written;
};

namespace detail {

// The count a scan of `input` under `format` answers, each field stored into
// `targets`; a format the running program computed can ask for what no
// conversion does, which ends the run with an error. `scope_path`,
// `time_format` and `timeunit_power` are what the call site
// states for `%m` and `%t`, which no format states.
[[nodiscard]] auto ScanImpl(
    ScanInput& input, const String& format, const String& scope_path,
    const TimeFormat& time_format, std::int64_t timeunit_power,
    std::span<const ScanTarget> targets) -> ScanCount;

// Where one converted field is stored: the value itself, an integral one
// written through its words, which are laid back out in it when the slot ends.
template <typename T>
class ScanSlot {
 public:
  explicit ScanSlot(T& out) : out_(&out) {
  }
  [[nodiscard]] auto Target() -> ScanTarget {
    return out_;
  }

 private:
  T* out_;
};

template <IntegralValue T>
class ScanSlot<T> {
 public:
  explicit ScanSlot(T& out) : words_(out.AsMutableWords()) {
  }
  [[nodiscard]] auto Target() -> ScanTarget {
    return words_.MutableView();
  }

 private:
  ScopedWordsWrite words_;
};

}  // namespace detail

// The same, into a value of a type the library defines, where it lies.
template <typename T>
  requires(
      IntegralValue<T> || kIsReal<T> || std::same_as<T, String> ||
      std::same_as<T, BitVec>)
void StoreField(const ScanField& field, T& out) {
  detail::ScanSlot<T> slot(out);
  StoreField(field, slot.Target());
}

// LRM 21.3.4.3. Reads `input` under `format` and completes with the count of
// input items, the count of outputs written, and one value per output, each of
// the type it is read at. A value no conversion reached is its type's default,
// which the caller stores nowhere.
template <typename... Targets>
auto Scan(
    ScanInput& input, const String& format, const String& scope_path,
    const TimeFormat& time_format, std::int64_t timeunit_power,
    base::SourceLocation at) -> Tuple<Integer, Integer, Targets...> {
  const base::SourceLocationScope bound(at);
  Tuple<Integer, Integer, Targets...> answer;
  [&]<std::size_t... I>(std::index_sequence<I...>) {
    std::tuple<detail::ScanSlot<Targets>...> slots(
        answer.template Component<I + 2>()...);
    const std::array<ScanTarget, sizeof...(Targets)> targets{
        std::get<I>(slots).Target()...};
    const ScanCount count = detail::ScanImpl(
        input, format, scope_path, time_format, timeunit_power, targets);
    answer.template Component<0>() = Integer::FromInt(count.items);
    answer.template Component<1>() =
        Integer::FromInt(static_cast<std::int64_t>(count.outputs_written));
  }(std::index_sequence_for<Targets...>{});
  return answer;
}

// LRM 21.3.4.3 `$sscanf`, a scan of the characters of a string or of an
// unpacked array of bytes.
template <typename... Targets>
auto ScanString(
    const ByteString& input, const String& format, const String& scope_path,
    const TimeFormat& time_format, std::int64_t timeunit_power,
    base::SourceLocation at) -> Tuple<Integer, Integer, Targets...> {
  StringScanInput source(input.View());
  return Scan<Targets...>(
      source, format, scope_path, time_format, timeunit_power, at);
}

}  // namespace lyra::value
