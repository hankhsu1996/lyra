#include <cstdint>
#include <gtest/gtest.h>
#include <limits>
#include <optional>
#include <ranges>
#include <vector>

#include "lyra/runtime/part_path.hpp"
#include "lyra/runtime/var.hpp"

namespace {

using lyra::runtime::EndOf;
using lyra::runtime::PositionRun;
using lyra::runtime::PositionsASliceWrites;
using lyra::runtime::Within;

constexpr std::int64_t kLast = std::numeric_limits<std::int64_t>::max();

auto Positions(std::ranges::iota_view<std::int64_t, std::int64_t> run)
    -> std::vector<std::int64_t> {
  std::vector<std::int64_t> positions;
  for (const std::int64_t position : run) {
    positions.push_back(position);
  }
  return positions;
}

// A run is kept to the positions it shares with the one it is taken within,
// none where they do not meet, and a start before the first is no position.
TEST(PositionRunTest, ARunIsKeptToWhatItIsTakenWithin) {
  const PositionRun inside =
      Within({.first = 2, .count = 4}, {.first = 0, .count = 4});
  EXPECT_EQ(inside.first, 2);
  EXPECT_EQ(inside.count, 2);
  const PositionRun before =
      Within({.first = -3, .count = 4}, {.first = 0, .count = 4});
  EXPECT_EQ(before.first, 0);
  EXPECT_EQ(before.count, 1);
  EXPECT_EQ(
      Within({.first = 9, .count = 2}, {.first = 0, .count = 4}).count, 0);
  EXPECT_EQ(EndOf({.first = 2, .count = 4}), 6);
}

// A position a select names may be any the program computes (LRM 11.5.1), so a
// run starting near the last position there is ends there rather than
// wrapping, and what it shares with another run is still the positions both
// hold.
TEST(PositionRunTest, ARunReachingPastTheLastPositionEndsThere) {
  EXPECT_EQ(EndOf({.first = kLast - 1, .count = 4}), kLast);
  const PositionRun shared = Within(
      {.first = kLast - 1, .count = 4}, {.first = kLast - 2, .count = 4});
  EXPECT_EQ(shared.first, kLast - 1);
  EXPECT_EQ(shared.count, 1);
}

// A slice writes the elements it names that the array holds (LRM 7.4.5, 7.6):
// none from a start past the array, however far the count would reach, none
// where the count names no element, and none where the start names no
// position.
TEST(PositionRunTest, ASliceWritesOnlyTheElementsTheArrayHolds) {
  EXPECT_EQ(
      Positions(PositionsASliceWrites(-2, 4, 8)),
      (std::vector<std::int64_t>{0, 1}));
  EXPECT_EQ(
      Positions(PositionsASliceWrites(6, 4, 8)),
      (std::vector<std::int64_t>{6, 7}));
  EXPECT_TRUE(Positions(PositionsASliceWrites(kLast - 1, 4, 8)).empty());
  EXPECT_TRUE(Positions(PositionsASliceWrites(2, 0, 8)).empty());
  EXPECT_TRUE(Positions(PositionsASliceWrites(2, -3, 8)).empty());
  EXPECT_TRUE(Positions(PositionsASliceWrites(std::nullopt, 4, 8)).empty());
}

}  // namespace
