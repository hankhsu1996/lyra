#pragma once

#include <cstdint>

namespace lyra::support {

// The words opening every block of a table of evaluations, a bit a row: the
// rows that hold an evaluation, those that hold none and that none takes yet
// since waits of the last one are still queued, those whose evaluation stands
// for several that go on alike, and those that began at this tick. The words
// after them are the property's own.
//
// From the last of them on, the words say how an evaluation goes on.
inline constexpr std::uint32_t kLiveEvaluationsWord = 0;
inline constexpr std::uint32_t kLeavingEvaluationsWord = 1;
inline constexpr std::uint32_t kSharedEvaluationsWord = 2;
inline constexpr std::uint32_t kBegunEvaluationsWord = 3;
inline constexpr std::uint32_t kFixedEvaluationWords = 4;

// How many evaluations a block holds, a bit of a machine word each. The number
// of a row is that of its block times this, and its place in the block.
inline constexpr std::uint32_t kEvaluationsOfABlock = 64;

// In place of the number of an evaluation's row, that there is none.
inline constexpr std::uint64_t kNoEvaluation = ~std::uint64_t{0};

// The last tick of a window of ticks that goes on without end.
inline constexpr std::uint64_t kNoLastTick = ~std::uint64_t{0};

}  // namespace lyra::support
