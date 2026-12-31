#include "lyra/runtime/ways_by_number.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <gtest/gtest.h>
#include <optional>
#include <span>
#include <string>
#include <utility>
#include <vector>

#include "lyra/runtime/integer_range.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/rng.hpp"

namespace {

using lyra::runtime::CountingBudget;
using lyra::runtime::DrawRng;
using lyra::runtime::Integer;
using lyra::runtime::IntegerRange;
using lyra::runtime::Natural;
using lyra::runtime::RandomSeed;
using lyra::runtime::WaysByNumber;
using lyra::runtime::WaysInWindows;

constexpr std::size_t kRoomy = std::size_t{1} << 30U;

// `count` ranges, a gap of `gap` numbers after each: every second one of 40
// numbers, whose sums are a polynomial, and the others of 5, which are listed.
auto RangesApart(std::size_t count, Integer gap) -> std::vector<IntegerRange> {
  std::vector<IntegerRange> out;
  Integer low = 3;
  for (std::size_t i = 0; i < count; ++i) {
    const Integer length = i % 2 == 0 ? 40 : 5;
    out.push_back({.low = low, .high = low + length - 1});
    low += length + gap;
  }
  return out;
}

// One way for each number of `numbers`, summed `stride` apart.
auto OneWayEach(std::vector<IntegerRange> numbers, Integer stride)
    -> WaysByNumber {
  CountingBudget budget{.kept = kRoomy, .read = kRoomy};
  const std::array products{
      WaysByNumber::Product{.numbers = std::move(numbers), .factors = {}}};
  return *WaysByNumber::Of(products, stride, budget);
}

auto WindowOver(const WaysByNumber& of, IntegerRange range) -> WaysInWindows {
  return {
      .of = &of,
      .windows = {
          {.low = {.at_zero = range.low, .slope = 0},
           .high = {.at_zero = range.high, .slope = 0}}}};
}

// The ways a window has are those of its numbers added one by one, and a number
// drawn from it is one of them, wherever the window starts and ends: within a
// range, between two, past them all, and however many lie in it whole.
TEST(WaysByNumberTest, AWindowHasTheWaysOfItsNumbers) {
  for (const Integer stride : {1, 3}) {
    SCOPED_TRACE("stride " + std::to_string(static_cast<int>(stride)));
    const std::vector<IntegerRange> numbers = RangesApart(6, 4);
    const WaysByNumber ways = OneWayEach(numbers, stride);
    const auto has = [&](Integer number) {
      return std::ranges::any_of(numbers, [&](const IntegerRange& range) {
        return range.low <= number && number <= range.high;
      });
    };
    const Integer last = numbers.back().high + 6;
    DrawRng rng{RandomSeed{1}};
    for (Integer low = 0; low <= last; ++low) {
      std::uint64_t counted = 0;
      for (Integer high = low; high <= last; high += stride) {
        counted += has(high) ? 1 : 0;
        const WaysInWindows window =
            WindowOver(ways, {.low = low, .high = high});
        ASSERT_EQ(window.At(0), Natural{counted})
            << static_cast<int>(low) << " to " << static_cast<int>(high);
        if (counted == 0) {
          continue;
        }
        const Integer drawn = window.Draw(0, window.At(0), rng).number;
        EXPECT_TRUE(
            has(drawn) && low <= drawn && drawn <= high &&
            (drawn - low) % stride == 0);
      }
    }
  }
}

// Each number a window has is drawn about as often as any other, over ranges
// before, between and after the ones at the window's ends.
TEST(WaysByNumberTest, EveryNumberOfAWindowIsDrawn) {
  const std::vector<IntegerRange> numbers = RangesApart(5, 4);
  const WaysByNumber ways = OneWayEach(numbers, 1);
  const WaysInWindows window = WindowOver(
      ways, {.low = numbers.front().low + 38, .high = numbers.back().low + 1});
  constexpr std::uint64_t kNumbers = 2 + 5 + 40 + 5 + 2;
  ASSERT_EQ(window.At(0), Natural{kNumbers});
  std::vector<int> drawn(static_cast<std::size_t>(numbers.back().high) + 1, 0);
  DrawRng rng{RandomSeed{2}};
  constexpr int kDrawsOfEach = 200;
  for (std::uint64_t i = 0; i < kNumbers * kDrawsOfEach; ++i) {
    ++drawn[static_cast<std::size_t>(window.Draw(0, window.At(0), rng).number)];
  }
  std::uint64_t met = 0;
  for (const int times : drawn) {
    if (times != 0) {
      ++met;
      EXPECT_NEAR(times, kDrawsOfEach, 80);
    }
  }
  EXPECT_EQ(met, kNumbers);
}

// Adding up a window costs its two ends and not the ranges between them, so
// what a number of a chain of values costs does not grow with how many ranges
// the one before is counted by.
TEST(WaysByNumberTest, AWindowOverManyRangesCostsItsEnds) {
  const auto read_over = [](std::size_t count) {
    const std::vector<IntegerRange> numbers = RangesApart(count, 4);
    const WaysByNumber ways = OneWayEach(numbers, 1);
    const WaysInWindows window = WindowOver(
        ways,
        {.low = numbers.front().low + 1, .high = numbers.back().high - 1});
    CountingBudget budget{.kept = kRoomy, .read = kRoomy};
    const std::array products{WaysByNumber::Product{
        .numbers = {{.low = 0, .high = 9}}, .factors = {&window}}};
    EXPECT_TRUE(WaysByNumber::Of(products, 1, budget).has_value());
    return kRoomy - budget.read;
  };
  EXPECT_EQ(read_over(8), read_over(1000));
}

}  // namespace
