#pragma once

#include <algorithm>
#include <array>
#include <cstdint>
#include <limits>
#include <optional>
#include <string_view>

#include "lyra/base/time.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/real.hpp"

namespace lyra::base {
class OutputStream;
}  // namespace lyra::base

namespace lyra::runtime {

class RuntimeEffects;

// Writes `time` as a count with its unit beside it, `301000ps`, as C++ writes a
// duration. The unit is the one the precision is stated in, whatever the time,
// so two times of one run compare by their digits. It asks for no memory.
void WriteTimestamp(base::OutputStream& out, Timestamp time);

// A time so written, or with any other unit of time (`2200ns`), as ticks of
// 10^`precision_power` seconds; none where `text` is not one, is finer than a
// tick can state, or counts past 64 bits.
[[nodiscard]] auto ReadTicks(std::string_view text, std::int8_t precision_power)
    -> std::optional<SimTime>;

// `value` times 10^`exponent`, for an exponent of zero or more, capping at the
// widest duration rather than wrapping. The cap is not defensive: LRM 9.4.1
// gives a negative delay the value of its own bits read as an unsigned
// integer, which is a wait no simulation reaches, and wrapping would turn
// exactly that into a short one.
auto MultiplyByPowerOfTen(SimDuration value, int exponent) noexcept
    -> SimDuration;

// Amounts of time as ticks of the global time precision (LRM 3.14.3), for a run
// whose precision is known: what one step of each power of ten a scope may name
// is in ticks is fixed then, so converting an amount is one multiply.
class TickScale {
 public:
  explicit TickScale(std::int8_t global_power);

  // `steps` of 10^`unit_power` seconds, rounded to 10^`precision_power` (LRM
  // 3.14.1), as ticks: exact where the precision is no finer than a tick, and
  // rounded to the nearest, a half up, where it is finer, capping at the widest
  // duration as `MultiplyByPowerOfTen` does. A scope that states its precision
  // is never finer than a tick, since the tick is the smallest of those; one
  // left to the default time unit (LRM 3.14.2.3) may be finer.
  [[nodiscard]] auto Ticks(
      SimDuration steps, std::int8_t unit_power,
      std::int8_t precision_power) const -> SimDuration {
    if (precision_power < global_power_) [[unlikely]] {
      return FinerThanATick(steps, unit_power, precision_power);
    }
    // A whole number of units is a whole number of precision steps, so
    // rounding to the precision leaves it as it is, and where the precision is
    // no finer than a tick neither is the unit.
    const Step& step =
        steps_.at(std::max(unit_power, precision_power) - kFinestPower);
    return steps > step.most ? std::numeric_limits<SimDuration>::max()
                             : steps * step.ticks;
  }

 private:
  // Every delay asks for its ticks, and only a scope left to the default time
  // unit can be finer than one, so that case alone is a call.
  [[nodiscard]] auto FinerThanATick(
      SimDuration steps, std::int8_t unit_power,
      std::int8_t precision_power) const -> SimDuration;

  // A scope's unit and precision are 1, 10 or 100 of a second or of one of its
  // thousandths down to the femtosecond (LRM 3.14.2.1).
  static constexpr std::int8_t kFinestPower = -15;
  static constexpr std::int8_t kCoarsestPower = 2;

  // One step of a power no finer than a tick, as ticks, and the most steps
  // that do not overflow the widest duration once multiplied.
  struct Step {
    SimDuration ticks = 0;
    SimDuration most = 0;
  };

  std::int8_t global_power_;
  std::array<Step, kCoarsestPower - kFinestPower + 1> steps_;
};

// `ticks` as steps of 10^`unit_power` seconds: exact where the step is the
// finer, and rounded to the nearest, a half up, where it is the coarser.
auto TicksToSteps(
    SimTime ticks, std::int8_t unit_power, std::int8_t global_power) noexcept
    -> SimTime;
// `ticks` as such steps, keeping any fractional part.
auto TicksToRealSteps(
    SimTime ticks, std::int8_t unit_power, std::int8_t global_power) noexcept
    -> double;

// The current time scaled to `unit_power` and rounded to the nearest integer
// (only the unit conversion rounds; precision does not).
auto NowInUnit(RuntimeEffects& runtime, std::int8_t unit_power) -> SimTime;

// $time (LRM 20.3.1): the current time in `unit_power`, rounded to the
// nearest integer.
auto SimTimeInUnit(RuntimeEffects& runtime, std::int64_t unit_power)
    -> value::Time;

// $stime (LRM 20.3.2): the low 32 bits of the $time value, as an unsigned
// integer.
auto STimeInUnit(RuntimeEffects& runtime, std::int64_t unit_power)
    -> value::IntUnsigned;

// $realtime (LRM 20.3.3): the current time scaled to `unit_power` as a real,
// keeping any fractional part.
auto RealTimeInUnit(RuntimeEffects& runtime, std::int64_t unit_power)
    -> value::Real;

}  // namespace lyra::runtime
