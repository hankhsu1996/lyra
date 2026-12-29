#include "lyra/runtime/sim_time.hpp"

#include <algorithm>
#include <array>
#include <charconv>
#include <cstdint>
#include <limits>
#include <memory>
#include <optional>
#include <string_view>
#include <system_error>

#include "lyra/base/output_stream.hpp"
#include "lyra/base/time.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/value/format.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/real.hpp"

namespace lyra::runtime {

namespace {

// `value` divided by 10^`exponent`, for an exponent of zero or more, rounded
// to the nearest integer, a half up.
auto DivideByPowerOfTen(SimDuration value, int exponent) noexcept
    -> SimDuration {
  SimDuration divisor = 1;
  for (int i = 0; i < exponent; ++i) {
    if (divisor > std::numeric_limits<SimDuration>::max() / 10) return 0;
    divisor *= 10;
  }
  const SimDuration remainder = value % divisor;
  return (value / divisor) + (remainder >= divisor - remainder ? 1 : 0);
}

// The powers of ten of a second that are a unit of time by themselves
// (LRM 3.14, Table 3-1).
constexpr std::array<std::int8_t, 6> kUnitPowers{0, -3, -6, -9, -12, -15};

}  // namespace

void WriteTimestamp(base::OutputStream& out, Timestamp time) {
  const value::TimeUnitSpelling step =
      value::TimeUnitSpellingOf(time.precision_power);
  out.WriteDecimal(std::uint64_t{time.ticks});
  // A step of 10 or 100 of the unit is written as zeros after the digits, since
  // the product may be past the widest count.
  if (time.ticks != 0) {
    for (std::uint64_t zeros = step.count; zeros > 1; zeros /= 10) {
      out.Write("0");
    }
  }
  out.Write(step.unit);
}

auto ReadTicks(std::string_view text, std::int8_t precision_power)
    -> std::optional<SimTime> {
  std::uint64_t count = 0;
  const char* const last = std::to_address(text.end());
  const auto [rest, error] =
      std::from_chars(std::to_address(text.begin()), last, count);
  if (error != std::errc{}) {
    return std::nullopt;
  }
  const auto* const unit = std::ranges::find(
      kUnitPowers, std::string_view(rest, last),
      [](std::int8_t power) { return value::TimeUnitSpellingOf(power).unit; });
  if (unit == kUnitPowers.end()) {
    return std::nullopt;
  }
  if (*unit > precision_power) {
    count = MultiplyByPowerOfTen(count, *unit - precision_power);
  }
  for (std::int8_t power = *unit; power < precision_power; ++power) {
    if (count % 10 != 0) {
      return std::nullopt;
    }
    count /= 10;
  }
  return count;
}

auto MultiplyByPowerOfTen(SimDuration value, int exponent) noexcept
    -> SimDuration {
  SimDuration result = value;
  for (int i = 0; i < exponent; ++i) {
    if (result > std::numeric_limits<SimDuration>::max() / 10) {
      return std::numeric_limits<SimDuration>::max();
    }
    result *= 10;
  }
  return result;
}

TickScale::TickScale(std::int8_t global_power) : global_power_(global_power) {
  for (int power = std::max<int>(global_power, kFinestPower);
       power <= kCoarsestPower; ++power) {
    Step& step = steps_.at(power - kFinestPower);
    step.ticks = MultiplyByPowerOfTen(1, power - global_power);
    step.most = std::numeric_limits<SimDuration>::max() / step.ticks;
  }
}

auto TickScale::FinerThanATick(
    SimDuration steps, std::int8_t unit_power,
    std::int8_t precision_power) const -> SimDuration {
  return DivideByPowerOfTen(
      MultiplyByPowerOfTen(steps, unit_power - precision_power),
      global_power_ - precision_power);
}

auto TicksToSteps(
    SimTime ticks, std::int8_t unit_power, std::int8_t global_power) noexcept
    -> SimTime {
  const int coarser_by = unit_power - global_power;
  return coarser_by >= 0 ? DivideByPowerOfTen(ticks, coarser_by)
                         : MultiplyByPowerOfTen(ticks, -coarser_by);
}

auto NowInUnit(RuntimeEffects& runtime, std::int8_t unit_power) -> SimTime {
  return TicksToSteps(
      runtime.Now(), unit_power, runtime.GlobalPrecisionPower());
}

auto SimTimeInUnit(RuntimeEffects& runtime, std::int64_t unit_power)
    -> value::Time {
  return value::Time::FromInt(
      static_cast<std::int64_t>(
          NowInUnit(runtime, static_cast<std::int8_t>(unit_power))));
}

auto STimeInUnit(RuntimeEffects& runtime, std::int64_t unit_power)
    -> value::IntUnsigned {
  const SimTime scaled =
      NowInUnit(runtime, static_cast<std::int8_t>(unit_power));
  return value::IntUnsigned::FromInt(
      static_cast<std::int64_t>(static_cast<std::uint32_t>(scaled)));
}

auto TicksToRealSteps(
    SimTime ticks, std::int8_t unit_power, std::int8_t global_power) noexcept
    -> double {
  const int coarser_by = unit_power - global_power;
  const auto amount = static_cast<double>(ticks);
  return coarser_by >= 0
             ? amount / static_cast<double>(MultiplyByPowerOfTen(1, coarser_by))
             : amount *
                   static_cast<double>(MultiplyByPowerOfTen(1, -coarser_by));
}

auto RealTimeInUnit(RuntimeEffects& runtime, std::int64_t unit_power)
    -> value::Real {
  return value::Real{TicksToRealSteps(
      runtime.Now(), static_cast<std::int8_t>(unit_power),
      runtime.GlobalPrecisionPower())};
}

}  // namespace lyra::runtime
