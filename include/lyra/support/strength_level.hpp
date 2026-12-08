#pragma once

#include <cstddef>
#include <cstdint>

namespace lyra::support {

// The strength scale LRM Table 28-7 numbers, which every contribution to a
// net's resolution sits at. Shared vocabulary: the compiler reads a level off
// what a declaration or an assignment states, and the runtime compares levels
// to decide which contribution determines a position. The four a driver can
// state (supply, strong, pull, weak) and the three a stored charge is held at
// (large, medium, small) interleave on one scale, which is why they are one
// enumeration rather than two.
//
// This is an ordered scale and so not a dispatch set: what reads it compares
// position -- where two contributions differ, the stronger determines the
// positions it drives (LRM 28.12.1) -- rather than naming a member. High
// impedance is the bottom, and a contribution there determines nothing.
enum class StrengthLevel : std::uint8_t {
  kHighImpedance,
  kSmall,
  kMedium,
  kWeak,
  kLarge,
  kPull,
  kStrong,
  kSupply,
};

inline constexpr std::size_t kStrengthLevelCount = 8;

// The drive strength a driver states (LRM 28.11): the level it gives a 0 at and
// the level it gives a 1 at. The two may differ, and either may be high
// impedance, which makes that value a z, though not both (LRM 28.11). A
// driver giving an x then occupies every level from its 0
// strength to its 1 strength (LRM 28.12.2), which is why a driver carries the
// pair and not one level.
struct DriveStrength {
  StrengthLevel strength0;
  StrengthLevel strength1;

  auto operator==(const DriveStrength&) const -> bool = default;
};

// A drive strength giving a 0 and a 1 at one level.
constexpr auto DriveBothAt(StrengthLevel level) -> DriveStrength {
  return {.strength0 = level, .strength1 = level};
}

// What a driver stating no strength drives at (LRM 10.3.4).
inline constexpr DriveStrength kStrongDrive =
    DriveBothAt(StrengthLevel::kStrong);

}  // namespace lyra::support
