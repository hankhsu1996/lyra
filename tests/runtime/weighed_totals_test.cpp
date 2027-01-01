#include "lyra/runtime/weighed_totals.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <gtest/gtest.h>
#include <map>
#include <span>
#include <string>
#include <utility>
#include <vector>

#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/term_facts.hpp"
#include "lyra/runtime/value_set.hpp"
#include "lyra/runtime/ways_by_number.hpp"
#include "tests/framework/chi_squared.hpp"

namespace {

using lyra::runtime::BinaryOperator;
using lyra::runtime::ConstraintTerms;
using lyra::runtime::CountingBudget;
using lyra::runtime::DrawRng;
using lyra::runtime::LeafId;
using lyra::runtime::RandomSeed;
using lyra::runtime::TermFacts;
using lyra::runtime::TermId;
using lyra::runtime::ValueRange;
using lyra::runtime::ValueSet;
using lyra::runtime::WeighedTotals;
using lyra::test::Cell;
using lyra::test::ChiSquaredDeviate;

// The number of each value, as the sums read it.
using List = std::vector<std::int64_t>;

constexpr std::uint32_t kSumWidth = 48;

// Relations over the values of one problem.
class Relations {
 public:
  Relations(ConstraintTerms& terms, std::vector<TermId> values, bool is_signed)
      : terms_(&terms), values_(std::move(values)), is_signed_(is_signed) {
  }

  // What the values come to, each so many times.
  void SumAtMost(std::span<const std::int64_t> times, std::int64_t most) {
    stated_.push_back(terms_->Not(Less(Wide(most), Sum(times))));
  }
  void SumAtLeast(std::span<const std::int64_t> times, std::int64_t least) {
    stated_.push_back(terms_->Not(Less(Sum(times), Wide(least))));
  }
  // That `b` lies no less than `by` past `a`.
  void Past(std::size_t a, std::size_t b, std::int64_t by) {
    stated_.push_back(terms_->Not(Less(
        ValueAt(b),
        terms_->Binary(BinaryOperator::kAdd, ValueAt(a), Wide(by)))));
  }
  void Differ(std::span<const std::size_t> places) {
    std::vector<TermId> of;
    for (const std::size_t place : places) {
      of.push_back(values_[place]);
    }
    stated_.push_back(terms_->AllDifferent(of));
  }
  // That a value is in `low` where the bit at `chosen_by` is clear, and in
  // `high` where it is set.
  void Chosen(
      std::size_t place, std::size_t chosen_by, const ValueSet& low,
      const ValueSet& high) {
    for (const std::uint64_t kind : {0U, 1U}) {
      if ((kind == 0 ? low : high) ==
          ValueSet::All(terms_->WidthOf(values_[place]))) {
        continue;
      }
      stated_.push_back(terms_->Or(
          terms_->Not(
              terms_->Equal(values_[chosen_by], terms_->Number(kind, 1))),
          terms_->IsAmong(values_[place], kind == 0 ? low : high)));
    }
  }
  // That `a` times `b` is no more than `most`.
  void ProductAtMost(std::size_t a, std::size_t b, std::int64_t most) {
    stated_.push_back(terms_->Not(Less(
        Wide(most),
        terms_->Binary(BinaryOperator::kMultiply, ValueAt(a), ValueAt(b)))));
  }

  [[nodiscard]] auto Stated() const -> const std::vector<TermId>& {
    return stated_;
  }

 private:
  auto Wide(std::int64_t number) -> TermId {
    constexpr std::uint64_t kMask = (std::uint64_t{1} << kSumWidth) - 1;
    return terms_->Number(
        static_cast<std::uint64_t>(number) & kMask, kSumWidth);
  }
  auto ValueAt(std::size_t place) -> TermId {
    return is_signed_ ? terms_->SignExtend(values_[place], kSumWidth)
                      : terms_->ZeroExtend(values_[place], kSumWidth);
  }
  auto Less(TermId a, TermId b) -> TermId {
    return terms_->Binary(BinaryOperator::kLessSigned, a, b);
  }
  auto Sum(std::span<const std::int64_t> times) -> TermId {
    TermId sum = Wide(0);
    for (std::size_t i = 0; i < times.size(); ++i) {
      if (times[i] == 0) {
        continue;
      }
      const TermId added = terms_->Binary(
          BinaryOperator::kMultiply, ValueAt(i),
          Wide(times[i] < 0 ? -times[i] : times[i]));
      sum = terms_->Binary(
          times[i] < 0 ? BinaryOperator::kSubtract : BinaryOperator::kAdd, sum,
          added);
    }
    return sum;
  }

  ConstraintTerms* terms_;
  std::vector<TermId> values_;
  bool is_signed_;
  std::vector<TermId> stated_;
};

// One way for the values to be, which no other of its problem shares a list
// with, and the same said of a list.
struct Way {
  std::function<void(Relations&)> state;
  std::function<bool(const List&)> holds;
};
struct Problem {
  std::vector<std::uint32_t> widths;
  std::vector<Way> ways;
  bool is_signed = false;
  // By the values, what each may be; any number where there is none.
  std::vector<ValueSet> domains = {};
  // Which lists are counted together, where there are too many to count each.
  std::function<std::size_t(const List&)> together = {};
};

auto Added(const List& of, std::span<const std::int64_t> times)
    -> std::int64_t {
  std::int64_t sum = 0;
  for (std::size_t i = 0; i < times.size(); ++i) {
    sum += of[i] * times[i];
  }
  return sum;
}

auto EveryFourth(std::uint32_t width) -> ValueSet {
  std::vector<ValueRange> numbers;
  for (std::uint64_t i = 0; i < std::uint64_t{1} << width; i += 4) {
    numbers.push_back({.low = i, .high = i});
  }
  return ValueSet(std::move(numbers));
}

auto Problems() -> std::map<std::string, Problem> {
  const auto at_most = [](std::vector<std::int64_t> times, std::int64_t most) {
    return Way{
        .state = [=](Relations& of) { of.SumAtMost(times, most); },
        .holds = [=](const List& of) { return Added(of, times) <= most; }};
  };
  const auto at_least = [](std::vector<std::int64_t> times,
                           std::int64_t least) {
    return Way{
        .state = [=](Relations& of) { of.SumAtLeast(times, least); },
        .holds = [=](const List& of) { return Added(of, times) >= least; }};
  };
  const auto past = [](std::size_t a, std::size_t b, std::int64_t by) {
    return Way{
        .state = [=](Relations& of) { of.Past(a, b, by); },
        .holds = [=](const List& of) { return of[b] >= of[a] + by; }};
  };
  const auto differ = [](std::vector<std::size_t> places) {
    return Way{
        .state = [=](Relations& of) { of.Differ(places); },
        .holds =
            [=](const List& of) {
              for (std::size_t i = 0; i < places.size(); ++i) {
                for (std::size_t j = 0; j < i; ++j) {
                  if (of[places[i]] == of[places[j]]) {
                    return false;
                  }
                }
              }
              return true;
            }};
  };
  const auto chosen = [](std::size_t place, std::size_t by, ValueSet low,
                         ValueSet high) {
    return Way{
        .state = [=](Relations& of) { of.Chosen(place, by, low, high); },
        .holds =
            [=](const List& of) {
              return (of[by] == 0 ? low : high)
                  .Contains(static_cast<std::uint64_t>(of[place]));
            }};
  };
  const auto product = [](std::size_t a, std::size_t b, std::int64_t most) {
    return Way{
        .state = [=](Relations& of) { of.ProductAtMost(a, b, most); },
        .holds = [=](const List& of) { return of[a] * of[b] <= most; }};
  };
  const auto all = [](std::vector<Way> ways) {
    return Way{
        .state =
            [=](Relations& of) {
              for (const Way& way : ways) {
                way.state(of);
              }
            },
        .holds =
            [=](const List& of) {
              return std::ranges::all_of(
                  ways, [&](const Way& way) { return way.holds(of); });
            }};
  };
  const std::vector<std::int64_t> once{1, 1, 1, 1};
  const std::vector<std::int64_t> rising{1, 2, 3, 4};
  const Way in_order = all({past(0, 1, 0), past(1, 2, 0), past(2, 3, 0)});
  const Way rising_strictly =
      all({past(0, 1, 1), past(1, 2, 1), past(2, 3, 1)});
  // Each at most three past the one before.
  const Way near = all({past(1, 0, -3), past(2, 1, -3), past(3, 2, -3)});
  const std::vector<std::uint32_t> four{4, 4, 4, 4};
  const std::vector<std::uint32_t> wider{5, 5, 5, 5};
  return {
      {"nothing, at most", {.widths = four, .ways = {at_most(rising, 40)}}},
      {"nothing, at least", {.widths = four, .ways = {at_least(rising, 118)}}},
      {"nothing, two totals",
       {.widths = four,
        .ways = {all({at_most(rising, 60), at_least({3, 1, 2, 1}, 45)})}}},
      {"nothing, between",
       {.widths = four,
        .ways = {all({at_least(rising, 50), at_most(rising, 56)})}}},
      {"in order, at most",
       {.widths = wider, .ways = {all({in_order, at_most(once, 40)})}}},
      {"in order, at least",
       {.widths = wider, .ways = {all({in_order, at_least(once, 85)})}}},
      {"in order, two totals",
       {.widths = wider,
        .ways = {all(
            {in_order, at_most(once, 40), at_least({3, 1, 0, 1}, 34)})}}},
      {"rising, at most",
       {.widths = wider, .ways = {all({rising_strictly, at_most(once, 40)})}}},
      {"differ, at most",
       {.widths = four,
        .ways = {all({differ({0, 1, 2, 3}), at_most(once, 14)})}}},
      {"differ, at least",
       {.widths = four,
        .ways = {all({differ({0, 1, 2, 3}), at_least(once, 42)})}}},
      {"differ, of unlike numbers",
       {.widths = four,
        .ways = {all({differ({0, 1, 2, 3}), at_most(once, 18)})},
        .domains =
            {ValueSet::All(4), ValueSet::Of(ValueRange{.low = 2, .high = 9}),
             ValueSet({{.low = 0, .high = 4}, {.low = 11, .high = 14}}),
             ValueSet::Of(ValueRange{.low = 5, .high = 15})}}},
      {"differ and in order, at most",
       {.widths = wider,
        .ways = {all({in_order, differ({0, 1, 2, 3}), at_most(once, 30)})}}},
      {"near, at most",
       {.widths = four, .ways = {all({near, at_most(rising, 34)})}}},
      {"near, at least",
       {.widths = wider, .ways = {all({near, at_least(once, 95)})}}},
      {"near, two totals",
       {.widths = wider,
        .ways = {all({near, at_most(once, 40), at_least({1, 0, 1, 3}, 34)})}}},
      {"one taken off",
       {.widths = four,
        .ways = {all({past(0, 1, 0), at_most({3, -1, 2, 1}, 16)})}}},
      {"in order, one taken off",
       {.widths = wider,
        .ways = {all({in_order, at_most({-1, 2, -1, 1}, 14)})}}},
      {"below zero",
       {.widths = four,
        .ways = {all({in_order, at_most(once, -15)})},
        .is_signed = true}},
      {"each in one of two totals",
       {.widths = four,
        .ways = {all({at_most({2, 1, 1, 0}, 22), at_most({0, 1, 2, 3}, 34)})}}},
      {"in order, numbers with others between",
       {.widths = wider,
        .ways = {all({in_order, at_most(once, 34)})},
        .domains =
            {ValueSet({{.low = 0, .high = 5}, {.low = 20, .high = 24}}),
             ValueSet::All(5),
             ValueSet(
                 {{.low = 3, .high = 3},
                  {.low = 9, .high = 14},
                  {.low = 27, .high = 30}}),
             ValueSet::Of(ValueRange{.low = 8, .high = 31})}}},
      {"a kind each, at most",
       {.widths = {4, 4, 4, 1, 1, 1},
        .ways = {all(
            {chosen(
                 0, 3, ValueSet::Of(ValueRange{.low = 0, .high = 6}),
                 ValueSet::Of(ValueRange{.low = 4, .high = 13})),
             chosen(
                 1, 4, ValueSet::Of(ValueRange{.low = 0, .high = 6}),
                 ValueSet::Of(ValueRange{.low = 4, .high = 13})),
             chosen(
                 2, 5, ValueSet::Of(ValueRange{.low = 0, .high = 6}),
                 ValueSet::Of(ValueRange{.low = 4, .high = 13})),
             at_most({1, 1, 1}, 11)})}}},
      {"a kind each that asks one thing",
       {.widths = {4, 4, 4, 1, 1},
        .ways = {all(
            {chosen(
                 0, 3, ValueSet::All(4),
                 ValueSet::Of(ValueRange{.low = 4, .high = 13})),
             chosen(
                 1, 4, ValueSet::Of(ValueRange{.low = 0, .high = 3}),
                 ValueSet::All(4)),
             at_most({1, 1, 1}, 14)})}}},
      {"a kind and a factor, every fourth number",
       {.widths = {6, 6, 1, 3},
        .ways = {all(
            {past(0, 1, 0),
             chosen(
                 0, 2, ValueSet::All(6),
                 ValueSet::Of(ValueRange{.low = 9, .high = 33})),
             product(1, 3, 90), at_most({2, 1}, 110)})},
        .domains =
            {EveryFourth(6), EveryFourth(6), ValueSet::All(1),
             ValueSet::All(3)}}},
      {"a factor, at least",
       {.widths = {4, 4, 4, 3},
        .ways = {all(
            {past(0, 1, 0), product(2, 3, 20), at_least({1, 1, 1}, 30)})}}},
      {"one of several ways",
       {.widths = {4, 4, 4},
        .ways =
            {all({differ({0, 1, 2}), at_most({1, 1, 1}, 14)}),
             all({past(0, 1, 0), past(1, 2, 0), at_least({1, 2, 3}, 60)}),
             at_most({5, 3, 2}, 45)}}},
      {"one of two ways, another with no solution",
       {.widths = {4, 4, 4},
        .ways =
            {all({past(0, 1, 1), past(1, 2, 1), at_most({1, 1, 1}, 2)}),
             all({past(1, 0, 0), at_most({5, 3, 2}, 45)}),
             all({past(0, 1, 1), past(1, 2, 0), at_most({1, 1, 1}, 20)})}}},
      {"differ, a kind each",
       {.widths = {4, 4, 4, 1, 1},
        .ways = {all(
            {differ({0, 1, 2}),
             chosen(
                 0, 3, ValueSet::Of(ValueRange{.low = 0, .high = 6}),
                 ValueSet::Of(ValueRange{.low = 4, .high = 13})),
             chosen(
                 1, 4, ValueSet::Of(ValueRange{.low = 2, .high = 9}),
                 ValueSet::All(4)),
             at_most({1, 1, 1}, 13)})}}},
      {"exactly",
       {.widths = four,
        .ways = {all({at_least(rising, 40), at_most(rising, 40)})}}},
      {"in order, every fourth number",
       {.widths = {6, 6, 6},
        .ways = {all({past(0, 1, 0), past(1, 2, 0), at_most({1, 1, 2}, 130)})},
        .domains = std::vector(3, EveryFourth(6))}},
      {"in order, one a single number",
       {.widths = wider,
        .ways = {all({in_order, at_most(once, 44)})},
        .domains =
            {ValueSet::All(5), ValueSet::Of(9), ValueSet::All(5),
             ValueSet::All(5)}}},
      {"bits among wider ones",
       {.widths = {1, 1, 5, 5}, .ways = {at_most({9, 5, 2, 1}, 30)}}},
      {"one of two ways, one without a total",
       {.widths = {4, 4, 4},
        .ways =
            {all({past(0, 1, 0), past(0, 2, 3)}),
             all({past(0, 1, 0), at_most({5, 3, 2}, 45)})}}},
      {"blocks of several numbers",
       {.widths = {13, 2, 2}, .ways = {at_most({1, 500, 500}, 2'200)}}},
      {"blocks of several numbers, in order",
       {.widths = {11, 11, 3},
        .ways = {all({past(0, 1, 0), at_most({1, 1, 300}, 2'040)})},
        .together =
            [](const List& of) {
              const auto cell = ((((of[0] / 150) * 16) + (of[1] / 150)) * 25) +
                                ((of[0] % 5) * 5) + (of[1] % 5);
              return static_cast<std::size_t>((cell * 8) + of[2]);
            }}},
  };
}

// The lists `way` of `problem` allows, by trying each.
auto SolutionsOf(const Problem& problem, const Way& way) -> std::vector<List> {
  std::vector<List> out;
  List list(problem.widths.size(), 0);
  const auto go = [&](const auto& self, std::size_t at) -> void {
    if (at == list.size()) {
      if (way.holds(list)) {
        out.push_back(list);
      }
      return;
    }
    const std::int64_t count = std::int64_t{1} << problem.widths[at];
    for (std::int64_t number = 0; number < count; ++number) {
      if (!problem.domains.empty() &&
          !problem.domains[at].Contains(static_cast<std::uint64_t>(number))) {
        continue;
      }
      list[at] =
          problem.is_signed && number >= count / 2 ? number - count : number;
      self(self, at + 1);
    }
  };
  go(go, 0);
  return out;
}

// Whatever ties values beside their sums, whichever way each sum is bound, a
// draw that is kept is a solution, and each comes as often as any other.
TEST(WeighedTotalsTest, EverySolutionIsDrawnAlike) {
  constexpr std::size_t kDrawsOfEach = 30;
  constexpr std::size_t kDrawsTogether = 300'000;
  constexpr std::size_t kRoomy = std::size_t{1} << 30U;
  for (const auto& [name, problem] : Problems()) {
    SCOPED_TRACE(name);
    // By the way and what is counted together.
    std::map<std::pair<std::size_t, List>, Cell> cells;
    std::size_t solutions = 0;
    const auto cell_of = [&](std::size_t way, const List& list) {
      return std::pair{
          way, problem.together
                   ? List{static_cast<std::int64_t>(problem.together(list))}
                   : list};
    };
    ConstraintTerms terms;
    TermFacts facts(terms);
    std::vector<LeafId> leaves;
    std::vector<TermId> values;
    for (const std::uint32_t width : problem.widths) {
      leaves.push_back(terms.Leaf(width));
      values.push_back(terms.TermOf(leaves.back()));
    }
    const LeafId which = terms.Leaf(8);
    std::vector<WeighedTotals::Case> cases;
    for (std::size_t i = 0; i < problem.ways.size(); ++i) {
      for (const List& list : SolutionsOf(problem, problem.ways[i])) {
        ++solutions;
        cells[cell_of(i, list)].expected += 1;
      }
      Relations relations(terms, values, problem.is_signed);
      problem.ways[i].state(relations);
      WeighedTotals::Case& of = cases.emplace_back();
      of.fixed.emplace_back(which, i);
      of.component = {
          .leaves = leaves,
          .domains = problem.domains,
          .relations = relations.Stated()};
      if (problem.domains.empty()) {
        for (const std::uint32_t width : problem.widths) {
          of.component.domains.push_back(ValueSet::All(width));
        }
      }
    }
    EXPECT_GT(solutions, 200U);
    CountingBudget budget{.kept = kRoomy, .read = kRoomy};
    const auto of = WeighedTotals::Of(terms, facts, cases, budget);
    EXPECT_TRUE(of.has_value());
    if (!of.has_value()) {
      continue;
    }
    for (const std::vector<bool>& holding : of->RelationsThatHold()) {
      EXPECT_FALSE(std::ranges::contains(holding, false));
    }
    const std::size_t draws =
        problem.together ? kDrawsTogether : kDrawsOfEach * solutions;
    DrawRng rng{RandomSeed{7}};
    std::size_t made = 0;
    for (std::size_t kept = 0; kept < draws;) {
      ++made;
      ASSERT_LT(made, 200 * draws);
      std::vector<std::pair<LeafId, std::uint64_t>> drawn;
      if (!of->DrawOnce(rng, drawn).is_solution) {
        EXPECT_TRUE(drawn.empty());
        continue;
      }
      ASSERT_EQ(drawn.size(), leaves.size() + 1);
      std::ranges::sort(drawn);
      List list;
      for (std::size_t i = 0; i < leaves.size(); ++i) {
        const auto number = static_cast<std::int64_t>(drawn[i].second);
        const std::int64_t count = std::int64_t{1} << problem.widths[i];
        list.push_back(
            problem.is_signed && number >= count / 2 ? number - count : number);
      }
      const std::size_t way = drawn.back().second;
      ASSERT_TRUE(problem.ways[way].holds(list));
      const auto found = cells.find(cell_of(way, list));
      ASSERT_NE(found, cells.end());
      found->second.seen += 1;
      ++kept;
    }
    // Too few are due in some of the cells for the test's approximation, which
    // are taken as one.
    constexpr double kFewest = 8;
    std::vector<Cell> seen;
    Cell rest;
    for (auto& [list, cell] : cells) {
      cell.expected *=
          static_cast<double>(draws) / static_cast<double>(solutions);
      if (cell.expected >= kFewest) {
        seen.push_back(cell);
      } else {
        rest.expected += cell.expected;
        rest.seen += cell.seen;
      }
    }
    if (rest.expected >= kFewest) {
      seen.push_back(rest);
    }
    const double deviate = ChiSquaredDeviate(seen);
    EXPECT_LT(deviate, 4.0);
    EXPECT_GT(deviate, -4.0);
  }
}

// A sum as wide as its values adds some of them as numbers below zero, so two
// that are the same bits may be told as unlike numbers, and what they add up to
// may be past what the width holds. A relation said to hold does all the same.
TEST(WeighedTotalsTest, WhatIsSaidToHoldDoesHoweverValuesAreRead) {
  constexpr std::uint32_t kWidth = 4;
  constexpr std::size_t kDraws = 20'000;
  constexpr std::size_t kRoomy = std::size_t{1} << 30U;
  ConstraintTerms terms;
  TermFacts facts(terms);
  std::vector<LeafId> leaves;
  std::vector<TermId> values;
  for (std::size_t i = 0; i < 3; ++i) {
    leaves.push_back(terms.Leaf(kWidth));
    values.push_back(terms.TermOf(leaves.back()));
  }
  const TermId sum = terms.Binary(
      BinaryOperator::kAdd,
      terms.Binary(BinaryOperator::kAdd, values[0], values[1]), values[2]);
  const std::vector<WeighedTotals::Case> cases{
      {.fixed = {},
       .component = {
           .leaves = leaves,
           .domains =
               {ValueSet({{.low = 0, .high = 2}, {.low = 14, .high = 15}}),
                ValueSet::All(kWidth), ValueSet::All(kWidth)},
           .relations = {
               terms.AllDifferent(values),
               terms.Not(terms.Binary(
                   BinaryOperator::kLess, terms.Number(5, kWidth), sum))}}}};
  CountingBudget budget{.kept = kRoomy, .read = kRoomy};
  const auto of = WeighedTotals::Of(terms, facts, cases, budget);
  ASSERT_TRUE(of.has_value());
  const std::vector<bool>& holding = of->RelationsThatHold().front();
  EXPECT_TRUE(holding[1]);
  DrawRng rng{RandomSeed{8}};
  std::size_t kept = 0;
  for (std::size_t i = 0; i < kDraws; ++i) {
    std::vector<std::pair<LeafId, std::uint64_t>> drawn;
    if (!of->DrawOnce(rng, drawn).is_solution) {
      continue;
    }
    ++kept;
    ASSERT_EQ(drawn.size(), leaves.size());
    std::ranges::sort(drawn);
    const std::uint64_t x = drawn[0].second;
    const std::uint64_t y = drawn[1].second;
    const std::uint64_t z = drawn[2].second;
    ASSERT_LE((x + y + z) % (std::uint64_t{1} << kWidth), 5U);
    if (holding[0]) {
      ASSERT_TRUE(x != y && y != z && x != z) << x << " " << y << " " << z;
    }
  }
  EXPECT_GT(kept, 0U);
}

// Values in one order are drawn by it, and what ties them in any further way is
// left to check, which is said: some draws break that and none breaks the rest.
TEST(WeighedTotalsTest, WhatDrawsDoNotMeetIsNotSaidToHold) {
  constexpr std::uint32_t kWidth = 5;
  constexpr std::size_t kDraws = 5'000;
  constexpr std::size_t kRoomy = std::size_t{1} << 30U;
  struct Apart {
    std::size_t from = 0;
    std::size_t to = 0;
    std::int64_t least = 0;
  };
  const std::vector<std::vector<Apart>> problems{
      // Within three of each other either way.
      {{.from = 0, .to = 1, .least = -3}, {.from = 1, .to = 0, .least = -3}},
      // Two values past one.
      {{.from = 0, .to = 1}, {.from = 0, .to = 2}},
  };
  for (std::size_t at = 0; at < problems.size(); ++at) {
    SCOPED_TRACE(at);
    ConstraintTerms terms;
    TermFacts facts(terms);
    std::vector<WeighedTotals::Case> cases(1);
    auto& [leaves, domains, relations] = cases.front().component;
    std::vector<TermId> values;
    for (std::size_t i = 0; i < 3; ++i) {
      leaves.push_back(terms.Leaf(kWidth));
      domains.push_back(ValueSet::All(kWidth));
      values.push_back(terms.TermOf(leaves.back()));
    }
    Relations stated(terms, values, false);
    for (const Apart& apart : problems[at]) {
      stated.Past(apart.from, apart.to, apart.least);
    }
    const std::vector<std::int64_t> once{1, 1, 1};
    stated.SumAtMost(once, 40);
    relations = stated.Stated();
    CountingBudget budget{.kept = kRoomy, .read = kRoomy};
    const auto of = WeighedTotals::Of(terms, facts, cases, budget);
    ASSERT_TRUE(of.has_value());
    const std::vector<bool>& holding = of->RelationsThatHold().front();
    EXPECT_TRUE(holding.back());
    std::vector<std::size_t> broken(problems[at].size(), 0);
    DrawRng rng{RandomSeed{9}};
    for (std::size_t i = 0; i < kDraws; ++i) {
      std::vector<std::pair<LeafId, std::uint64_t>> drawn;
      if (!of->DrawOnce(rng, drawn).is_solution) {
        continue;
      }
      std::ranges::sort(drawn);
      List list;
      for (const auto& [leaf, number] : drawn) {
        list.push_back(static_cast<std::int64_t>(number));
      }
      ASSERT_LE(Added(list, once), 40);
      for (std::size_t j = 0; j < broken.size(); ++j) {
        const Apart& apart = problems[at][j];
        broken[j] += list[apart.to] < list[apart.from] + apart.least ? 1U : 0U;
      }
    }
    for (std::size_t j = 0; j < broken.size(); ++j) {
      EXPECT_TRUE(!holding[j] || broken[j] == 0) << j;
    }
    EXPECT_GT(std::ranges::max(broken), 0U);
  }
}

// How many ways some hundreds of values in order may be is past what a double
// holds, and they are drawn all the same.
TEST(WeighedTotalsTest, ALongOrderIsDrawn) {
  constexpr std::size_t kCount = 300;
  constexpr std::int64_t kMost = 300'000'000'000;
  constexpr std::size_t kDraws = 200;
  constexpr std::size_t kRoomy = std::size_t{1} << 30U;
  ConstraintTerms terms;
  TermFacts facts(terms);
  std::vector<WeighedTotals::Case> cases(1);
  auto& [leaves, domains, relations] = cases.front().component;
  std::vector<TermId> values;
  for (std::size_t i = 0; i < kCount; ++i) {
    leaves.push_back(terms.Leaf(32));
    domains.push_back(ValueSet::All(32));
    values.push_back(terms.TermOf(leaves.back()));
  }
  Relations stated(terms, values, false);
  for (std::size_t i = 1; i < kCount; ++i) {
    stated.Past(i - 1, i, 0);
  }
  const std::vector<std::int64_t> once(kCount, 1);
  stated.SumAtMost(once, kMost);
  relations = stated.Stated();
  CountingBudget budget{.kept = kRoomy, .read = kRoomy};
  const auto of = WeighedTotals::Of(terms, facts, cases, budget);
  ASSERT_TRUE(of.has_value());
  EXPECT_FALSE(std::ranges::contains(of->RelationsThatHold().front(), false));
  DrawRng rng{RandomSeed{10}};
  std::size_t kept = 0;
  for (std::size_t i = 0; i < kDraws; ++i) {
    std::vector<std::pair<LeafId, std::uint64_t>> drawn;
    if (!of->DrawOnce(rng, drawn).is_solution) {
      continue;
    }
    ++kept;
    ASSERT_EQ(drawn.size(), kCount);
    std::ranges::sort(drawn);
    List list;
    for (const auto& [leaf, number] : drawn) {
      list.push_back(static_cast<std::int64_t>(number));
    }
    ASSERT_TRUE(std::ranges::is_sorted(list));
    ASSERT_LE(Added(list, once), kMost);
  }
  EXPECT_GT(kept, 0U);
}

// Values that are not drawn so, or not within what is allowed, are answered
// with none and never with draws of something else.
TEST(WeighedTotalsTest, WhatIsNotCountedIsRefused) {
  constexpr std::uint32_t kWidth = 8;
  constexpr std::size_t kRoomy = std::size_t{1} << 30U;
  constexpr std::size_t kScarce = 500;
  ConstraintTerms terms;
  TermFacts facts(terms);
  std::vector<WeighedTotals::Case> cases(1);
  auto& [leaves, domains, relations] = cases.front().component;
  std::vector<TermId> values;
  for (std::size_t i = 0; i < 3; ++i) {
    leaves.push_back(terms.Leaf(kWidth));
    domains.push_back(ValueSet::All(kWidth));
    values.push_back(terms.TermOf(leaves.back()));
  }
  Relations stated(terms, values, false);
  stated.SumAtMost(std::vector<std::int64_t>{3, 2, 1}, 300);
  relations = stated.Stated();
  const auto is_counted = [&](std::size_t kept, std::size_t read) {
    CountingBudget budget{.kept = kept, .read = read};
    return WeighedTotals::Of(terms, facts, cases, budget).has_value();
  };
  EXPECT_TRUE(is_counted(kRoomy, kRoomy));
  EXPECT_FALSE(is_counted(kScarce, kRoomy));
  EXPECT_FALSE(is_counted(kRoomy, kScarce));

  // A value no sum adds, which two that one adds are tied to.
  Relations tied(terms, values, false);
  tied.SumAtMost(std::vector<std::int64_t>{2, 1, 0}, 300);
  tied.ProductAtMost(0, 2, 900);
  relations = tied.Stated();
  EXPECT_TRUE(is_counted(kRoomy, kRoomy));
  tied.ProductAtMost(1, 2, 900);
  relations = tied.Stated();
  EXPECT_FALSE(is_counted(kRoomy, kRoomy));
}

}  // namespace
