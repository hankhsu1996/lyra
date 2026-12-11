#include "lyra/runtime/reaction_group.hpp"

#include <cstdint>
#include <gtest/gtest.h>
#include <optional>
#include <ranges>
#include <vector>

namespace {

using lyra::runtime::PendingPositions;

// Every place marked, taken from the first in turn.
auto TakeAll(PendingPositions& pending) -> std::vector<std::uint32_t> {
  std::vector<std::uint32_t> taken;
  while (const std::optional<std::uint32_t> next = pending.TakeFrom(0)) {
    taken.push_back(*next);
  }
  return taken;
}

// A group of one place, one word, a word and a place, and several words,
// marked at each word's edges: the marked places come back in order, once
// each, and none is left.
TEST(PendingPositionsTest, MarkedPlacesComeBackInOrderOnceEach) {
  for (const std::uint32_t positions : {1U, 64U, 65U, 130U}) {
    PendingPositions pending(positions);
    std::vector<std::uint32_t> marked;
    for (const std::uint32_t edge : {0U, 63U, 64U, 127U, 128U, 129U}) {
      if (edge < positions) {
        marked.push_back(edge);
      }
    }
    // Marked last first, and the last twice, which marks it once.
    for (const std::uint32_t position : std::views::reverse(marked)) {
      pending.Mark(position);
    }
    pending.Mark(marked.back());
    EXPECT_TRUE(pending.Any()) << positions;
    EXPECT_EQ(TakeAll(pending), marked) << positions;
    EXPECT_FALSE(pending.Any()) << positions;
  }
}

// Taking from a place passes over every place before it, in the same word and
// in words before it, and leaves those marked; a place cleared is not taken.
TEST(PendingPositionsTest, TakingFromAPlacePassesOverWhatIsBeforeIt) {
  PendingPositions pending(130);
  for (const std::uint32_t position : {3U, 70U, 71U, 129U}) {
    pending.Mark(position);
  }
  pending.Clear(70);
  EXPECT_EQ(pending.TakeFrom(4), std::optional<std::uint32_t>(71));
  EXPECT_EQ(pending.TakeFrom(72), std::optional<std::uint32_t>(129));
  EXPECT_EQ(pending.TakeFrom(72), std::nullopt);
  EXPECT_TRUE(pending.Any());
  EXPECT_EQ(pending.TakeFrom(0), std::optional<std::uint32_t>(3));
  EXPECT_FALSE(pending.Any());
  EXPECT_EQ(pending.TakeFrom(130), std::nullopt);
}

}  // namespace
