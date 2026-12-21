#pragma once

#include <cstdint>

namespace lyra::support {

// How a class property or a structure member is declared random (LRM 18.4):
// not at all, `rand`, or `randc`.
enum class RandomQualifier : std::uint8_t {
  kNone,
  kRand,
  kRandc,
};

// Whether a declaration so qualified is random at all.
[[nodiscard]] constexpr auto IsRandom(RandomQualifier random) -> bool {
  switch (random) {
    case RandomQualifier::kNone:
      return false;
    case RandomQualifier::kRand:
    case RandomQualifier::kRandc:
      return true;
  }
  return false;
}

// Whether a declaration so qualified is `randc`, whose values a call runs
// through in a cycle (LRM 18.4.2).
[[nodiscard]] constexpr auto IsCyclic(RandomQualifier random) -> bool {
  switch (random) {
    case RandomQualifier::kNone:
    case RandomQualifier::kRand:
      return false;
    case RandomQualifier::kRandc:
      return true;
  }
  return false;
}

}  // namespace lyra::support
