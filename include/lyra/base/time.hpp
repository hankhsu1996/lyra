#pragma once

#include <cstdint>

namespace lyra {

using SimTime = std::uint64_t;
using SimDuration = std::uint64_t;

inline constexpr std::int8_t kDefaultTimeUnitPower = -9;
inline constexpr std::int8_t kDefaultTimePrecisionPower = -9;

struct TimeResolution {
  std::int8_t unit_power = kDefaultTimeUnitPower;
  std::int8_t precision_power = kDefaultTimePrecisionPower;

  auto operator==(const TimeResolution&) const -> bool = default;
};

// A simulation time with what it counts beside it, `ticks` steps of
// 10^`precision_power` seconds, so it can be told to a reader who does not know
// the run's precision.
struct Timestamp {
  SimTime ticks = 0;
  std::int8_t precision_power = kDefaultTimePrecisionPower;
};

}  // namespace lyra
