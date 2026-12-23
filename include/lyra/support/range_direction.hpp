#pragma once

#include <cstdint>

#include "lyra/base/internal_error.hpp"

namespace lyra::support {

// Which way the indices of an array's dimension run from its left bound to its
// right one (LRM 20.7). The bounds alone do not say it: a dynamic array of one
// element and a fixed-size `[0:0]` have the same bounds and run opposite ways,
// and so do an empty one and a fixed-size `[0:-1]`, which holds two elements.
// Each is numbered as the `$increment` it answers, so zero is neither and a
// direction nobody stated is caught where it is read.
enum class RangeDirection : std::int8_t { kAscending = -1, kDescending = 1 };

// The way a fixed-size dimension declared `[left:right]` runs: descending where
// the left bound is at or above the right one. A dimension sized at run time
// always ascends.
[[nodiscard]] constexpr auto DeclaredDirection(
    std::int64_t left, std::int64_t right) -> RangeDirection {
  return left >= right ? RangeDirection::kDescending
                       : RangeDirection::kAscending;
}

[[nodiscard]] constexpr auto IsDescending(RangeDirection direction) -> bool {
  switch (direction) {
    case RangeDirection::kAscending:
      return false;
    case RangeDirection::kDescending:
      return true;
  }
  throw InternalError("support::IsDescending: unknown RangeDirection");
}

// What `$increment` answers of a dimension running `direction` (LRM 20.7),
// which is also how a direction crosses to the runtime.
[[nodiscard]] constexpr auto IncrementOf(RangeDirection direction)
    -> std::int64_t {
  return IsDescending(direction) ? 1 : -1;
}

// The direction of a dimension whose `$increment` is `increment`.
[[nodiscard]] constexpr auto DirectionOfIncrement(std::int64_t increment)
    -> RangeDirection {
  switch (increment) {
    case -1:
      return RangeDirection::kAscending;
    case 1:
      return RangeDirection::kDescending;
    default:
      throw InternalError(
          "support::DirectionOfIncrement: an increment is -1 or 1");
  }
}

}  // namespace lyra::support
