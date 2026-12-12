#pragma once

#include <cstdint>
#include <string>
#include <string_view>

#include "lyra/value/format.hpp"
#include "lyra/value/integral_fwd.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::value {

// Which way a value lying exactly halfway between the two nearest it rounds,
// named as LLVM's `RoundingMode` names them.
enum class RoundingMode : std::uint8_t {
  kNearestTiesToEven,
  kNearestTiesToAway,
};

// `number` (decimal digits after an optional '-') times 10^`shift`, written
// with `precision` fraction digits. The text is moved and never converted, so
// the result is exact at any width; digits past the precision round to the
// nearest, a tie as `ties` says.
[[nodiscard]] auto ShiftDecimalPoint(
    std::string_view number, std::int32_t shift, std::int32_t precision,
    RoundingMode ties) -> std::string;

// The unformatted form %u and %z write and read a value in (LRM 21.2.1.1,
// 21.3.4.3): the value in 32-bit units, the unit holding the least significant
// bit first, each unit in the machine's own byte order. %u writes its 2-value
// form, each unit's bits with an unknown or high-impedance bit as zero; %z its
// 4-value form, each unit as VPI's `s_vpi_vecval` holds it (LRM 38.15), its
// value bits and then its unknown bits, which are the planes a value is held
// in.
inline constexpr std::uint64_t kUnformattedUnitBits = 32;

// How many units the unformatted form of a value `width` bits wide takes.
[[nodiscard]] constexpr auto UnformattedUnits(std::uint64_t width)
    -> std::uint64_t {
  return (width + kUnformattedUnitBits - 1) / kUnformattedUnitBits;
}

// The bytes of `value` in that form, in `domain`; the bits of the last unit
// past the value's width are zero.
[[nodiscard]] auto UnformattedBytes(
    const ConstIntegralView& value, StateDomain domain) -> std::string;

// Integer-leaf format algorithm, reading the operand's planes directly -- the
// singular 4-state / sized / signed / X-Z-propagating algorithms (decimal,
// hex, octal, binary, char) all live behind this entry point.
[[nodiscard]] auto FormatIntegral(
    const FormatSpec& spec, const ConstIntegralView& value) -> std::string;

// LRM 21.2.1.7: the value's bytes render as ASCII characters, most significant
// byte first, and leading zeros are never printed -- they are what a string
// shorter than its integral leaves on the left (LRM 5.9). A zero byte after the
// first character renders as a space, so the text keeps one column per byte
// from there on. A byte with an x or z bit reads as zero, as a 2-state reading
// of it does (LRM 6.11.2). An unpacked array of bytes reads the same way, as
// the bytes of its stream.
[[nodiscard]] auto FormatStringBody(const ConstIntegralView& value)
    -> std::string;

// %t (LRM 20.4.3): a count of the calling scope's time unit
// (`spec.timeunit_power`) written in the design-wide display unit
// (`tf.units_power`) with the `$timeformat` precision, suffix and field width.
// An integral count is written exactly, at any width; where it has unknown or
// high-impedance bits it is written as the decimal conversion writes it (LRM
// 21.2.1.3), a letter in place of the number.
[[nodiscard]] auto FormatIntegralTime(
    const FormatSpec& spec, const ConstIntegralView& value,
    const TimeFormat& tf) -> std::string;

[[nodiscard]] auto FormatRealTime(
    const FormatSpec& spec, double value, const TimeFormat& tf) -> std::string;

}  // namespace lyra::value
