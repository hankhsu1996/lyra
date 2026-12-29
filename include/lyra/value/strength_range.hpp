#pragma once

#include <array>
#include <cstdint>
#include <string>
#include <string_view>

#include "lyra/base/function_ref.hpp"
#include "lyra/support/strength_level.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::value {

// The mnemonic `%v` writes each strength level as, by the level's number (LRM
// 21.2.1.4 Table 21-4).
inline constexpr std::array<std::string_view, support::kStrengthLevelCount>
    kStrengthMnemonics{"Hi", "Sm", "Me", "We", "La", "Pu", "St", "Su"};

// The strengths a scalar signal occupies, as the scale of LRM Figure 28-2 lays
// them out: a 0 at a level below the middle by the level's number, a 1 above it
// by its number, and high impedance in the middle. A 0 or a 1 of one strength
// is one point of it, and an L, an H, an x and a value of ambiguous strength
// each run from a low end to a high one (LRM 28.12.2).
struct StrengthRange {
  int low = 0;
  int high = 0;
};

// The strengths a driver giving `bit` at `strength` occupies: an x runs from
// the strength of its 0 to that of its 1 (LRM 28.12.2).
[[nodiscard]] auto StrengthRangeOf(
    FourStateBit bit, support::DriveStrength strength) -> StrengthRange;

// What `%v` writes `count` scalars as, `range_of` answering the strengths of
// the one at each position: each as the three characters LRM 21.2.1.4 gives
// one -- the mnemonic of its strength, or two of its levels, and its logic
// value -- the most significant first and a space between two.
[[nodiscard]] auto StrengthText(
    std::uint64_t count,
    base::FunctionRef<StrengthRange(std::uint64_t)> range_of) -> std::string;

}  // namespace lyra::value
