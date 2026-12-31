#include "lyra/runtime/ways_to_differ.hpp"

#include <algorithm>
#include <cmath>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <gtest/gtest.h>
#include <limits>
#include <map>
#include <optional>
#include <set>
#include <vector>

#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/value_set.hpp"
#include "lyra/runtime/ways_by_number.hpp"

namespace {

using lyra::runtime::CountingBudget;
using lyra::runtime::DrawBelow;
using lyra::runtime::DrawRng;
using lyra::runtime::Natural;
using lyra::runtime::RandomSeed;
using lyra::runtime::ValueSet;
using lyra::runtime::WaysToDiffer;

using NumbersByWays = WaysToDiffer::NumbersByWays;

constexpr CountingBudget kRoomy{
    .kept = std::size_t{1} << 24U, .read = std::size_t{1} << 28U};

auto Of(const std::vector<NumbersByWays>& values)
    -> std::optional<WaysToDiffer> {
  CountingBudget budget = kRoomy;
  return WaysToDiffer::Of(values, budget);
}

// The ways of each number as the numbers by their ways.
auto ByWays(const std::vector<std::uint64_t>& ways) -> NumbersByWays {
  NumbersByWays out;
  for (std::uint64_t number = 0; number < ways.size(); ++number) {
    if (ways[number] != 0) {
      ValueSet& numbers = out[Natural{ways[number]}];
      numbers = numbers | ValueSet::Of(number);
    }
  }
  return out;
}

// The ways of every choice of numbers that all differ, one of each value.
using Choices = std::map<std::vector<std::uint64_t>, std::uint64_t>;
auto TryingEach(const std::vector<std::vector<std::uint64_t>>& ways)
    -> Choices {
  Choices out;
  std::vector<std::uint64_t> chosen;
  const std::function<void(std::uint64_t)> choose = [&](std::uint64_t so_far) {
    if (chosen.size() == ways.size()) {
      out.emplace(chosen, so_far);
      return;
    }
    const std::vector<std::uint64_t>& of = ways[chosen.size()];
    for (std::uint64_t number = 0; number < of.size(); ++number) {
      if (of[number] != 0 &&
          std::ranges::find(chosen, number) == chosen.end()) {
        chosen.push_back(number);
        choose(so_far * of[number]);
        chosen.pop_back();
      }
    }
  };
  choose(1);
  return out;
}

// How many standard deviations off its mean the chi-square of `seen` lies,
// where each choice is to come up as often as it has ways.
auto DeviationsOff(
    const Choices& expected,
    const std::map<std::vector<std::uint64_t>, std::uint64_t>& seen) -> double {
  double all_ways = 0;
  double draws = 0;
  for (const auto& [choice, ways] : expected) {
    all_ways += static_cast<double>(ways);
  }
  for (const auto& [choice, times] : seen) {
    EXPECT_TRUE(expected.contains(choice));
    draws += static_cast<double>(times);
  }
  double sum = 0;
  for (const auto& [choice, ways] : expected) {
    const double mean = draws * static_cast<double>(ways) / all_ways;
    const auto at = seen.find(choice);
    const double off =
        (at == seen.end() ? 0.0 : static_cast<double>(at->second)) - mean;
    sum += off * off / mean;
  }
  const double freedom = static_cast<double>(expected.size()) - 1;
  return (sum - freedom) / std::sqrt(2 * freedom);
}

// The count is what trying every number for each value finds, whichever values
// are alike and whichever numbers, and wherever the numbers alike lie.
TEST(WaysToDifferTest, TheCountIsWhatTryingEachNumberFinds) {
  int none = 0;
  int some = 0;
  for (std::uint32_t problem = 0; problem < 500; ++problem) {
    DrawRng make{RandomSeed{problem}};
    const std::uint64_t kinds = 1 + DrawBelow(make, 3);
    const std::uint64_t numbers = 1 + DrawBelow(make, 7);
    std::vector<std::vector<std::uint64_t>> of_kind(kinds);
    for (std::vector<std::uint64_t>& ways : of_kind) {
      for (std::uint64_t i = 0; i < numbers; ++i) {
        ways.push_back(DrawBelow(make, 3));
      }
    }
    std::vector<std::vector<std::uint64_t>> ways;
    std::vector<NumbersByWays> values;
    for (std::uint64_t i = 1 + DrawBelow(make, 5); i-- > 0;) {
      ways.push_back(of_kind[DrawBelow(make, kinds)]);
      values.push_back(ByWays(ways.back()));
    }
    std::uint64_t expected = 0;
    for (const auto& [choice, of] : TryingEach(ways)) {
      expected += of;
    }
    const auto counted = Of(values);
    ASSERT_TRUE(counted.has_value());
    EXPECT_EQ(counted->Count(), Natural{expected}) << "problem " << problem;
    ++(expected == 0 ? none : some);
  }
  EXPECT_GT(none, 50);
  EXPECT_GT(some, 250);
}

// Each choice comes up as often as it has ways: values alike and not, numbers
// alike that lie apart, and as many values as there are numbers.
TEST(WaysToDifferTest, EachChoiceIsAsLikelyAsItsWays) {
  const std::vector<std::uint64_t> uneven{3, 1, 0, 3, 1, 2};
  const std::vector<std::uint64_t> middle{0, 1, 1, 1, 0, 0};
  const std::vector<std::uint64_t> whole{1, 1, 1, 1};
  const std::vector<std::vector<std::vector<std::uint64_t>>> problems{
      {uneven, middle, uneven},
      {middle, middle},
      {whole, whole, whole, whole},
      {uneven}};
  for (const auto& ways : problems) {
    std::vector<NumbersByWays> values;
    for (const std::vector<std::uint64_t>& of : ways) {
      values.push_back(ByWays(of));
    }
    const auto counted = Of(values);
    ASSERT_TRUE(counted.has_value());
    const Choices expected = TryingEach(ways);
    std::map<std::vector<std::uint64_t>, std::uint64_t> seen;
    DrawRng rng{RandomSeed{7}};
    std::size_t words = 0;
    for (std::size_t i = 0; i < 100 * expected.size(); ++i) {
      ++seen[counted->Draw(rng, words)];
    }
    EXPECT_LT(std::abs(DeviationsOff(expected, seen)), 5);
  }
}

// Values all alike are counted by n! times the sum over every n of the numbers
// of their ways times each other, which is a coefficient of the product of
// 1 + ways * z over the numbers.
TEST(WaysToDifferTest, ManyValuesAreCountedOverTheNumbers) {
  constexpr std::size_t kValues = 200;
  std::vector<std::uint64_t> ways;
  for (std::uint64_t number = 0; number < 256; ++number) {
    ways.push_back(std::min<std::uint64_t>(256, 301 - number));
  }
  std::vector<Natural> coefficients(kValues + 1);
  coefficients.front() = Natural{1};
  for (const std::uint64_t of : ways) {
    for (std::size_t i = kValues; i > 0; --i) {
      coefficients[i] = coefficients[i] + (coefficients[i - 1] * Natural{of});
    }
  }
  Natural expected = coefficients.back();
  for (std::uint64_t i = 2; i <= kValues; ++i) {
    expected = expected * Natural{i};
  }
  const auto counted = Of(std::vector<NumbersByWays>(kValues, ByWays(ways)));
  ASSERT_TRUE(counted.has_value());
  EXPECT_EQ(counted->Count(), expected);
  DrawRng rng{RandomSeed{9}};
  std::size_t words = 0;
  const auto drawn = counted->Draw(rng, words);
  EXPECT_EQ(std::set(drawn.begin(), drawn.end()).size(), kValues);
}

// Wide values nothing else is said of are counted by the numbers each of them
// finds left, for which the budget need not hold how few of them are left.
TEST(WaysToDifferTest, ManyWideValuesNeedLittle) {
  constexpr std::size_t kValues = 2000;
  const NumbersByWays whole{{Natural{1}, ValueSet::All(32)}};
  CountingBudget budget{.kept = 1U << 19U, .read = 1U << 22U};
  const auto counted =
      WaysToDiffer::Of(std::vector<NumbersByWays>(kValues, whole), budget);
  ASSERT_TRUE(counted.has_value());
  Natural expected{1};
  for (std::uint64_t taken = 0; taken < kValues; ++taken) {
    expected = expected * Natural{(std::uint64_t{1} << 32U) - taken};
  }
  EXPECT_EQ(counted->Count(), expected);
  EXPECT_LT(counted->HeldBytes(), std::size_t{1} << 20U);
  DrawRng rng{RandomSeed{9}};
  std::size_t words = 0;
  const auto drawn = counted->Draw(rng, words);
  EXPECT_EQ(std::set(drawn.begin(), drawn.end()).size(), kValues);
}

// Every number of a word may be taken, the greatest too.
TEST(WaysToDifferTest, NumbersMayFillAWord) {
  const NumbersByWays whole{{Natural{1}, ValueSet::All(64)}};
  const NumbersByWays greatest{
      {Natural{5}, ValueSet::Of(std::numeric_limits<std::uint64_t>::max())}};
  const auto counted = Of({whole, greatest, whole});
  ASSERT_TRUE(counted.has_value());
  const Natural others{std::numeric_limits<std::uint64_t>::max()};
  EXPECT_EQ(
      counted->Count(),
      Natural{5} * others *
          Natural{std::numeric_limits<std::uint64_t>::max() - 1});
  DrawRng rng{RandomSeed{9}};
  std::size_t words = 0;
  EXPECT_EQ(
      counted->Draw(rng, words)[1], std::numeric_limits<std::uint64_t>::max());
}

// Values of many kinds would have too much kept of them, and many of one kind
// too much read, and either is refused before anything is made or taken off the
// budget.
TEST(WaysToDifferTest, WhatCostsTooMuchIsRefusedAtOnce) {
  std::vector<NumbersByWays> unlike;
  for (std::uint64_t i = 0; i < 10; ++i) {
    unlike.push_back({{Natural{1}, ValueSet::Of({.low = i, .high = 255})}});
  }
  CountingBudget little_kept{.kept = 1U << 10U, .read = 1U << 30U};
  EXPECT_FALSE(WaysToDiffer::Of(unlike, little_kept).has_value());
  EXPECT_EQ(little_kept.kept, 1U << 10U);
  EXPECT_EQ(little_kept.read, 1U << 30U);

  const std::vector<NumbersByWays> alike(
      200, {{Natural{1}, ValueSet::Of({.low = 0, .high = 255})}});
  CountingBudget little_read{.kept = 1U << 20U, .read = 1U << 9U};
  EXPECT_FALSE(WaysToDiffer::Of(alike, little_read).has_value());
  EXPECT_EQ(little_read.kept, 1U << 20U);
  EXPECT_EQ(little_read.read, 1U << 9U);
}

}  // namespace
