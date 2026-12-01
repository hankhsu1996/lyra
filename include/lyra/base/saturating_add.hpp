#pragma once

#include <cstdint>
#include <limits>

namespace lyra::base {

// `a + b`, or the nearest value a 64-bit integer holds where the sum lies past
// it, as C++26's `std::add_sat` answers. A position the program computes may
// be any such integer (LRM 11.5.1), so the end of a run of positions from one
// is taken this way: no value has a position past the largest, and one there
// stands for every position beyond.
[[nodiscard]] constexpr auto SaturatingAdd(std::int64_t a, std::int64_t b)
    -> std::int64_t {
  constexpr std::int64_t kMax = std::numeric_limits<std::int64_t>::max();
  constexpr std::int64_t kMin = std::numeric_limits<std::int64_t>::min();
  if (b > 0 && a > kMax - b) {
    return kMax;
  }
  if (b < 0 && a < kMin - b) {
    return kMin;
  }
  return a + b;
}

}  // namespace lyra::base
