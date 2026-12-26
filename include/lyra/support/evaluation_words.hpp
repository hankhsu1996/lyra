#pragma once

#include <cstdint>

namespace lyra::support {

// The words opening every block of a table of evaluations, a bit a row: the
// rows that hold an evaluation, and those that began to at this tick. The words
// after them are the property's own.
inline constexpr std::uint32_t kLiveEvaluationsWord = 0;
inline constexpr std::uint32_t kBegunEvaluationsWord = 1;
inline constexpr std::uint32_t kFixedEvaluationWords = 2;

// How many evaluations a block holds, a bit of a machine word each. The number
// of a row is that of its block times this, and its place in the block.
inline constexpr std::uint32_t kEvaluationsOfABlock = 64;

// In place of the number of an evaluation's row, that there is none.
inline constexpr std::uint64_t kNoEvaluation = ~std::uint64_t{0};

// The last tick of a window of ticks that goes on without end.
inline constexpr std::uint64_t kNoLastTick = ~std::uint64_t{0};

}  // namespace lyra::support
