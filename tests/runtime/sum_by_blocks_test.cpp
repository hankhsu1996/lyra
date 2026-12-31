#include "lyra/runtime/sum_by_blocks.hpp"

#include <cstddef>
#include <cstdint>
#include <gtest/gtest.h>
#include <map>
#include <optional>
#include <string>
#include <vector>

#include "lyra/runtime/integer_range.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/ways_by_number.hpp"
#include "tests/framework/chi_squared.hpp"

namespace {

using lyra::runtime::CountingBudget;
using lyra::runtime::DrawRng;
using lyra::runtime::Integer;
using lyra::runtime::IntegerRange;
using lyra::runtime::Natural;
using lyra::runtime::RandomSeed;
using lyra::runtime::SumByBlocks;
using lyra::runtime::Times;
using lyra::test::Cell;
using lyra::test::ChiSquaredDeviate;

constexpr std::size_t kRoomy = std::size_t{1} << 30U;

struct Sum {
  std::vector<SumByBlocks::Summand> summands;
  std::vector<IntegerRange> sums;
};

// Sums a few thousand lists meet, of which each says how it is counted: by
// values of any factors, one of none and one of below zero among them, from the
// least they add or from the most, over a range, a few or one number, by a
// value that is less than the others' blocks are long, and by one whose blocks
// do not come out even.
auto Sums() -> std::map<std::string, Sum> {
  return {
      {"at most",
       {.summands =
            {{.most = 1000, .times = 97},
             {.most = 1000, .times = 101},
             {.most = 1000, .times = 60}},
        .sums = {{.low = 0, .high = 2000}}}},
      {"at least",
       {.summands =
            {{.most = 1000, .times = 97},
             {.most = 1000, .times = 101},
             {.most = 1000, .times = 60}},
        .sums = {{.low = 256'000, .high = 300'000}}}},
      {"exactly",
       {.summands =
            {{.most = 1000, .times = 7},
             {.most = 1000, .times = 3},
             {.most = 1000, .times = 5}},
        .sums = {{.low = 700, .high = 700}}}},
      {"between",
       {.summands =
            {{.most = 1000, .times = 7},
             {.most = 1000, .times = 3},
             {.most = 1000, .times = 5}},
        .sums = {{.low = 345, .high = 350}}}},
      {"in either of two ranges",
       {.summands =
            {{.most = 1000, .times = 97},
             {.most = 1000, .times = 101},
             {.most = 1000, .times = 60}},
        .sums = {{.low = 100, .high = 900}, {.low = 1700, .high = 1990}}}},
      {"one of two numbers",
       {.summands =
            {{.most = 1000, .times = 7},
             {.most = 1000, .times = 3},
             {.most = 1000, .times = 5}},
        .sums = {{.low = 300, .high = 300}, {.low = 610, .high = 612}}}},
      {"with one taken off",
       {.summands =
            {{.most = 12, .times = -97},
             {.most = 1000, .times = 101},
             {.most = 1000, .times = 60}},
        .sums = {{.low = -600, .high = 300}}}},
      {"with one not added and one that is little",
       {.summands =
            {{.most = 2, .times = 0},
             {.most = 5, .times = 3},
             {.most = 1000, .times = 101},
             {.most = 1000, .times = 60}},
        .sums = {{.low = 0, .high = 1500}}}},
      {"with one whose last block reaches past it",
       {.summands =
            {{.most = 100, .times = 10},
             {.most = 1000, .times = 101},
             {.most = 1000, .times = 60}},
        .sums = {{.low = 0, .high = 1200}}}},
  };
}

// The lists that make `sum`, by adding up each.
auto SolutionsOf(const Sum& sum) -> std::map<std::vector<Integer>, Cell> {
  std::map<std::vector<Integer>, Cell> out;
  std::vector<Integer> list(sum.summands.size(), 0);
  // The most and the least what follows each may add.
  std::vector<IntegerRange> after(sum.summands.size() + 1);
  for (std::size_t i = sum.summands.size(); i-- > 0;) {
    const auto [low, high] =
        Times({.low = 0, .high = sum.summands[i].most}, sum.summands[i].times);
    after[i] = {
        .low = after[i + 1].low + low, .high = after[i + 1].high + high};
  }
  const auto go = [&](const auto& self, std::size_t at, Integer added) -> void {
    if (added + after[at].low > sum.sums.back().high ||
        added + after[at].high < sum.sums.front().low) {
      return;
    }
    if (at == list.size()) {
      if (Holds(sum.sums, added)) {
        out.emplace(list, Cell{});
      }
      return;
    }
    for (Integer number = 0; number <= sum.summands[at].most; ++number) {
      list[at] = number;
      self(self, at + 1, added + (sum.summands[at].times * number));
    }
  };
  go(go, 0, 0);
  return out;
}

// Whatever a count may take, and so however large the blocks are, a draw that
// says it is a solution is one and each comes as often as any other.
TEST(SumByBlocksTest, EverySolutionIsDrawnAlikeWhateverTheBlocks) {
  constexpr std::size_t kDrawsOfEach = 30;
  for (const auto& [name, sum] : Sums()) {
    const std::map<std::vector<Integer>, Cell> solutions = SolutionsOf(sum);
    ASSERT_GT(solutions.size(), 100U) << name;
    ASSERT_LT(solutions.size(), 10'000U) << name;
    std::optional<Natural> last;
    bool has_missed = false;
    for (std::size_t read = 64; read <= kRoomy; read *= 2) {
      SCOPED_TRACE(name + ", words " + std::to_string(read));
      CountingBudget budget{.kept = kRoomy, .read = read};
      const auto of = SumByBlocks::Of(sum.summands, sum.sums, budget);
      if (!of.has_value() || (last.has_value() && *last == of->Count())) {
        continue;
      }
      last = of->Count();
      has_missed = has_missed || of->Count() > Natural{solutions.size()};
      std::map<std::vector<Integer>, Cell> cells = solutions;
      DrawRng rng{RandomSeed{5}};
      std::size_t kept = 0;
      std::size_t made = 0;
      while (kept < kDrawsOfEach * cells.size()) {
        ++made;
        ASSERT_LT(made, 100 * kDrawsOfEach * cells.size());
        const auto drawn = of->DrawOnce(rng).numbers;
        if (!drawn.has_value()) {
          continue;
        }
        const auto found = cells.find(*drawn);
        ASSERT_NE(found, cells.end());
        found->second.seen += 1;
        ++kept;
      }
      std::vector<Cell> seen;
      for (auto& [list, cell] : cells) {
        cell.expected = kDrawsOfEach;
        seen.push_back(cell);
      }
      EXPECT_LT(ChiSquaredDeviate(seen), 4.0);
      // As many of the lists are solutions as there are.
      const double share =
          static_cast<double>(kept) / static_cast<double>(made);
      EXPECT_NEAR(
          share,
          static_cast<double>(solutions.size()) /
              static_cast<double>(of->Count().Words().front()),
          0.02);
    }
    EXPECT_TRUE(has_missed) << name;
  }
}

// However many values a sum adds, each its own number of times, and however far
// it reaches, a fair share of draws are solutions once enough may be read.
TEST(SumByBlocksTest, AFairShareOfDrawsAreSolutions) {
  constexpr std::size_t kDraws = 400;
  constexpr std::size_t kEnough = std::size_t{1} << 26U;
  struct Case {
    std::size_t count = 0;
    Integer most = 0;
  };
  for (const auto& [count, most] : std::vector<Case>{
           {.count = 32, .most = 3'200},
           {.count = 32, .most = 12'800},
           {.count = 32, .most = 51'200},
           {.count = 32, .most = 4'000'000'000},
           {.count = 128, .most = 100'000'000}}) {
    std::vector<SumByBlocks::Summand> summands;
    for (std::size_t i = 0; i < count; ++i) {
      summands.push_back(
          {.most = 4'294'967'295, .times = static_cast<Integer>(count - i)});
    }
    for (const Integer least : {Integer{0}, most}) {
      SCOPED_TRACE(
          std::to_string(count) + " values, " +
          (least == 0 ? "at most " : "exactly ") +
          std::to_string(static_cast<std::uint64_t>(most)));
      CountingBudget budget{.kept = kEnough, .read = kEnough};
      const auto of =
          SumByBlocks::Of(summands, {{.low = least, .high = most}}, budget);
      ASSERT_TRUE(of.has_value());
      DrawRng rng{RandomSeed{6}};
      std::size_t kept = 0;
      for (std::size_t i = 0; i < kDraws; ++i) {
        kept += of->DrawOnce(rng).numbers.has_value() ? 1U : 0U;
      }
      EXPECT_GT(kept, kDraws / 32);
    }
  }
}

// A sum past all that is added has no list, nor has one that is little and that
// nothing makes.
TEST(SumByBlocksTest, ASumNothingMakesHasNoList) {
  const std::vector<SumByBlocks::Summand> summands{
      {.most = 1000, .times = 4}, {.most = 1000, .times = 6}};
  for (const IntegerRange& sum : std::vector<IntegerRange>{
           {.low = 13, .high = 13}, {.low = 10'001, .high = 20'000}}) {
    CountingBudget budget{.kept = kRoomy, .read = kRoomy};
    EXPECT_FALSE(SumByBlocks::Of(summands, {sum}, budget).has_value());
  }
}

// Nor has one so little apart that no whole units lie in it.
TEST(SumByBlocksTest, ASumBetweenTwoUnitsHasNoList) {
  CountingBudget budget{.kept = kRoomy, .read = kRoomy};
  EXPECT_FALSE(
      SumByBlocks::Of(
          {{{.most = 100, .times = 100'000'000},
            {.most = 100, .times = 200'000'000},
            {.most = 1, .times = 4'000'000'001}}},
          {{.low = 6'400'000'062, .high = 6'400'000'063}}, budget)
          .has_value());
}

// Where every factor is large, which numbers make a sum exactly is a question
// of what is left over, which no smaller unit answers, so few of what may be
// read is spent on it.
TEST(SumByBlocksTest, CountingEndsWhereSmallerUnitsKeepNoMoreDraws) {
  constexpr std::size_t kLittle = std::size_t{1} << 23U;
  constexpr Integer kSum = 4'000'000'000;
  for (const Integer count : {8, 32}) {
    SCOPED_TRACE(static_cast<int>(count));
    std::vector<SumByBlocks::Summand> summands;
    for (Integer i = 0; i < count; ++i) {
      summands.push_back({.most = 4'294'967'295, .times = 1000 + i});
    }
    CountingBudget budget{.kept = kRoomy, .read = kRoomy};
    ASSERT_TRUE(
        SumByBlocks::Of(summands, {{.low = kSum, .high = kSum}}, budget)
            .has_value());
    EXPECT_LT(kRoomy - budget.read, kLittle);
  }
}

}  // namespace
