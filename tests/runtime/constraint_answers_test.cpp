#include "lyra/runtime/constraint_answers.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <format>
#include <functional>
#include <gtest/gtest.h>
#include <iterator>
#include <limits>
#include <map>
#include <numeric>
#include <optional>
#include <random>
#include <set>
#include <span>
#include <string>
#include <tuple>
#include <utility>
#include <vector>

#include "lyra/base/simulation_error.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/distinct_values.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/randomize_work.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/value_set.hpp"
#include "tests/base/written_at.hpp"
#include "tests/framework/chi_squared.hpp"

namespace {

using lyra::runtime::BinaryOperator;
using lyra::runtime::CanAllDiffer;
using lyra::runtime::ConstraintTerms;
using lyra::runtime::CountValues;
using lyra::runtime::DrawBelow;
using lyra::runtime::DrawRng;
using lyra::runtime::HeldConditions;
using lyra::runtime::KeptAmong;
using lyra::runtime::LargestOfEach;
using lyra::runtime::LeafId;
using lyra::runtime::LeafTerms;
using lyra::runtime::Natural;
using lyra::runtime::PossibleAmong;
using lyra::runtime::QuestionBudget;
using lyra::runtime::RandomizeWork;
using lyra::runtime::RandomSeed;
using lyra::runtime::TermId;
using lyra::runtime::TermValue;
using lyra::runtime::ValueRange;
using lyra::runtime::ValueSet;
using lyra::runtime::ValuesToDraw;
using lyra::runtime::ValuesUpTo;
using lyra::test::Cell;
using lyra::test::ChiSquaredDeviate;

constexpr std::size_t kRoomy = std::size_t{1} << 16U;
constexpr std::size_t kCramped = 4;

// The most a question of a call plans on, but for how large a diagram it tries.
constexpr std::size_t kWorkOfAQuestion = std::size_t{1} << 23U;

// The work of a call that never runs out of it.
auto EndlessWork(std::size_t node_budget) -> RandomizeWork {
  return {
      {.nodes = node_budget, .work = kWorkOfAQuestion},
      std::numeric_limits<std::size_t>::max()};
}

// The values a draw gives `asked`, which it says is as likely to give any
// others.
auto DrawUniformly(
    ConstraintTerms& terms, std::span<const TermId> conditions,
    std::span<const TermId> asked, RandomizeWork& work, DrawRng& rng)
    -> std::optional<std::vector<TermValue>> {
  auto drawn = ValuesToDraw(terms, conditions, asked, work).Draw(rng, work);
  if (!drawn.has_value()) {
    return std::nullopt;
  }
  EXPECT_TRUE(drawn->uniform);
  return std::move(drawn->values);
}

// What a draw returns follows from the question and the generator alone (LRM
// 18.14): the draws that work the answer out return what later ones do once it
// is kept, asked of another problem that states other things around it, and
// what ones after them do once so much else has been asked that it is not. So
// does the work each draw spends.
TEST(ConstraintAnswersTest, ADrawDependsOnlyOnTheSeed) {
  for (const std::size_t budget : {kRoomy, kCramped}) {
    SCOPED_TRACE("budget " + std::to_string(budget));
    struct Drawn {
      std::vector<TermValue> values;
      std::size_t spent;
      auto operator==(const Drawn&) const -> bool = default;
    };
    const auto sequence = [&](int stated_before) {
      ConstraintTerms terms;
      TermId around = terms.Bool(true);
      for (int i = 0; i < stated_before; ++i) {
        around = terms.And(around, terms.AnyBit(terms.TermOf(terms.Leaf(8))));
      }
      RandomizeWork before = EndlessWork(budget);
      EXPECT_TRUE(PossibleAmong(terms, {}, std::array{around}, before).front());
      const TermId x = terms.TermOf(terms.Leaf(6));
      const TermId y = terms.TermOf(terms.Leaf(6));
      // 2560 pairs of 4096, too many to list where the budget is cramped.
      const std::array conditions{terms.Binary(
          BinaryOperator::kLess, terms.Binary(BinaryOperator::kAdd, x, y),
          terms.Number(40, 6))};
      DrawRng rng{RandomSeed{3}};
      std::vector<Drawn> draws;
      for (int i = 0; i < 50; ++i) {
        RandomizeWork work = EndlessWork(budget);
        auto values =
            DrawUniformly(terms, conditions, std::array{x, y}, work, rng)
                .value();
        draws.push_back({.values = std::move(values), .spent = work.Spent()});
      }
      return draws;
    };
    const std::vector<Drawn> first = sequence(0);
    EXPECT_TRUE(sequence(7) == first);
    // Each answer holds where every bit of the value asked for comes from,
    // tens of megabytes of it.
    ConstraintTerms large;
    DrawRng rng{RandomSeed{4}};
    RandomizeWork work = EndlessWork(budget);
    for (std::uint64_t i = 0; i < 6; ++i) {
      const TermId number = large.Number(i, 1U << 20U);
      EXPECT_EQ(
          DrawUniformly(large, {}, std::array{number}, work, rng)
              .value()
              .front()
              .front(),
          i);
    }
    EXPECT_TRUE(sequence(0) == first);
  }
}

// Every question is answered as trying each value answers it: about two values
// of three bits under conditions that tie them, leave one free, leave one value
// of each, and contradict each other.
TEST(ConstraintAnswersTest, EveryAnswerIsWhatTryingEachValueFinds) {
  constexpr std::uint32_t kWidth = 3;
  constexpr std::uint64_t kValues = 1U << kWidth;
  ConstraintTerms terms;
  const std::array leaves{terms.Leaf(kWidth), terms.Leaf(kWidth)};
  const TermId x = terms.TermOf(leaves[0]);
  const TermId y = terms.TermOf(leaves[1]);
  const TermId sum = terms.Binary(BinaryOperator::kAdd, x, y);
  const auto below = [&](TermId a, std::uint64_t bound) {
    return terms.Binary(BinaryOperator::kLess, a, terms.Number(bound, kWidth));
  };
  const auto is = [&](TermId a, std::uint64_t value) {
    return terms.Equal(a, terms.Number(value, kWidth));
  };
  const std::vector<std::vector<TermId>> problems{
      {},
      {below(sum, 3)},
      {below(x, 5), terms.Bool(true)},
      {is(x, 6), is(sum, 1)},
      {below(x, 2), is(sum, 5), terms.Not(is(y, 4))},
      {below(x, 2), is(x, 3)},
      // The largest of each value asked about stand in different answers.
      {terms.Or(below(x, 7), is(sum, 1))},
      {terms.Bool(false)}};
  // The second is computed, the third constant, and the fourth no more than a
  // part of the first read again.
  const std::vector<TermId> asked{
      x, sum, terms.Number(5, kWidth), terms.Slice(x, 1, 2)};
  // The third holds beside the first and not beside the first two.
  const std::vector<TermId> candidates{below(y, 5), is(y, 4),
                                       is(sum, 2),  terms.Bool(true),
                                       is(x, 7),    terms.Bool(false)};

  RandomizeWork work = EndlessWork(kRoomy);
  for (std::size_t p = 0; p < problems.size(); ++p) {
    SCOPED_TRACE("problem " + std::to_string(p));
    const std::vector<TermId>& conditions = problems[p];
    // What `of` come to at each assignment that meets the conditions.
    const auto tried = [&](std::vector<TermId> of) {
      std::vector<std::vector<TermValue>> all;
      for (std::uint64_t at = 0; at < kValues * kValues; ++at) {
        const LeafTerms held{
            {leaves[0], terms.Number(at % kValues, kWidth)},
            {leaves[1], terms.Number(at / kValues, kWidth)}};
        std::vector<TermId> settled = conditions;
        settled.insert(settled.end(), of.begin(), of.end());
        std::vector<TermId*> places;
        for (TermId& term : settled) {
          places.push_back(&term);
        }
        terms.Substitute(places, held);
        if (!std::ranges::all_of(
                settled.begin(),
                settled.begin() +
                    static_cast<std::ptrdiff_t>(conditions.size()),
                [&](TermId term) { return terms.IsHeld(term, true); })) {
          continue;
        }
        std::vector<TermValue>& values = all.emplace_back();
        for (std::size_t i = conditions.size(); i < settled.size(); ++i) {
          const auto words = terms.ConstantOf(settled[i]).value();
          values.emplace_back(words.begin(), words.end());
        }
      }
      return all;
    };

    const std::vector<std::vector<TermValue>> answers = tried(asked);
    const std::set<std::vector<TermValue>> values(
        answers.begin(), answers.end());
    const auto listed =
        ValuesUpTo(terms, conditions, asked, values.size(), work);
    ASSERT_TRUE(listed.has_value());
    EXPECT_EQ(listed->size(), values.size());
    EXPECT_EQ(
        std::set<std::vector<TermValue>>(listed->begin(), listed->end()),
        values);
    if (!values.empty()) {
      EXPECT_EQ(
          ValuesUpTo(terms, conditions, asked, values.size() - 1, work),
          std::nullopt);
    }
    EXPECT_EQ(
        CountValues(terms, conditions, asked, work), Natural{values.size()});
    DrawRng rng{RandomSeed{5}};
    std::set<std::vector<TermValue>> drawn;
    for (int i = 0; i < 1000; ++i) {
      if (const auto value =
              DrawUniformly(terms, conditions, asked, work, rng)) {
        drawn.insert(*value);
      }
    }
    EXPECT_EQ(drawn, values);
    // Asked for nothing, a draw says whether the conditions can hold.
    EXPECT_EQ(
        DrawUniformly(terms, conditions, {}, work, rng).has_value(),
        !values.empty());

    // Each over every answer, whether or not one answer holds them all.
    std::optional<std::vector<std::uint64_t>> largest;
    for (const std::vector<TermValue>& each : answers) {
      if (!largest.has_value()) {
        largest.emplace(each.size(), 0);
      }
      for (std::size_t i = 0; i < each.size(); ++i) {
        (*largest)[i] = std::max((*largest)[i], each[i].front());
      }
    }
    EXPECT_EQ(LargestOfEach(terms, conditions, asked, work), largest);

    const std::vector<std::vector<TermValue>> held = tried(candidates);
    std::vector<bool> possible;
    std::vector<bool> kept;
    std::vector<std::vector<TermValue>> left = held;
    for (std::size_t i = 0; i < candidates.size(); ++i) {
      const auto holds = [&](const std::vector<TermValue>& truths) {
        return truths[i].front() != 0;
      };
      possible.push_back(std::ranges::any_of(held, holds));
      kept.push_back(std::ranges::any_of(left, holds));
      if (kept.back()) {
        std::erase_if(left, [&](const auto& truths) { return !holds(truths); });
      }
    }
    EXPECT_EQ(PossibleAmong(terms, conditions, candidates, work), possible);
    EXPECT_EQ(
        KeptAmong(terms, conditions, candidates, work),
        held.empty() ? std::nullopt : std::optional(kept));
  }
}

// Problems made at random over a few narrow values, whatever relates them: the
// count is how many values the ones asked for take, the largest of each and
// which more relations can hold are what trying them all finds, each of those
// values is drawn about as often as any other, and nothing else is drawn,
// whether or not a diagram may be built.
TEST(ConstraintAnswersTest, AnyMixOfRelationsIsCountedAsTryingEachValueDoes) {
  constexpr std::uint32_t kRead = 5;
  constexpr int kProblems = 600;
  constexpr int kProblemsDrawn = 150;
  constexpr std::size_t kMostWatched = 12;
  constexpr int kDrawsOfEach = 150;
  for (int problem = 0; problem < kProblems; ++problem) {
    SCOPED_TRACE("problem " + std::to_string(problem));
    DrawRng make{RandomSeed{static_cast<std::uint32_t>(problem)}};
    const auto pick = [&](std::uint64_t below) {
      return DrawBelow(make, below);
    };
    ConstraintTerms terms;
    std::vector<LeafId> leaves;
    std::vector<TermId> read;
    std::uint64_t assignments = 1;
    for (std::uint64_t i = 2 + pick(3); i-- > 0;) {
      const auto width = static_cast<std::uint32_t>(1 + pick(3));
      leaves.push_back(terms.Leaf(width));
      const TermId leaf = terms.TermOf(leaves.back());
      read.push_back(
          pick(3) == 0 ? terms.SignExtend(leaf, kRead)
                       : terms.ZeroExtend(leaf, kRead));
      assignments <<= width;
    }
    const auto value = [&] -> TermId {
      return pick(4) == 0 ? terms.Number(pick(1U << kRead), kRead)
                          : read[pick(read.size())];
    };
    const auto computed = [&] -> TermId {
      constexpr std::array kOperators{
          BinaryOperator::kAdd,       BinaryOperator::kSubtract,
          BinaryOperator::kMultiply,  BinaryOperator::kDivide,
          BinaryOperator::kRemainder, BinaryOperator::kDivideSigned,
          BinaryOperator::kXor,       BinaryOperator::kRemainderSigned};
      return pick(2) == 0 ? value()
                          : terms.Binary(
                                kOperators.at(pick(kOperators.size())), value(),
                                value());
    };
    const auto related = [&] -> TermId {
      constexpr std::array kOperators{
          BinaryOperator::kEqual, BinaryOperator::kEqual, BinaryOperator::kLess,
          BinaryOperator::kLessSigned};
      const TermId holds = terms.Binary(
          kOperators.at(pick(kOperators.size())), computed(), computed());
      return pick(2) == 0 ? terms.Not(holds) : holds;
    };
    std::vector<TermId> conditions;
    for (std::uint64_t i = 1 + pick(5); i-- > 0;) {
      conditions.push_back(
          pick(2) == 0 ? related() : terms.Or(related(), related()));
    }
    std::vector<TermId> asked;
    for (const LeafId leaf : leaves) {
      if (pick(3) != 0) {
        asked.push_back(terms.TermOf(leaf));
      }
    }
    if (pick(4) == 0) {
      asked.push_back(computed());
    }
    std::vector<TermId> candidates;
    for (std::uint64_t i = pick(5); i-- > 0;) {
      candidates.push_back(related());
    }

    std::set<std::vector<TermValue>> values;
    // Which of the candidates each solution makes true.
    std::set<std::vector<bool>> truths;
    for (std::uint64_t at = 0; at < assignments; ++at) {
      LeafTerms held;
      std::uint64_t rest = at;
      for (const LeafId leaf : leaves) {
        const std::uint32_t width = terms.WidthOf(terms.TermOf(leaf));
        held.emplace(leaf, terms.Number(rest & ((1U << width) - 1), width));
        rest >>= width;
      }
      std::vector<TermId> settled = conditions;
      settled.insert(settled.end(), asked.begin(), asked.end());
      settled.insert(settled.end(), candidates.begin(), candidates.end());
      std::vector<TermId*> places;
      for (TermId& term : settled) {
        places.push_back(&term);
      }
      terms.Substitute(places, held);
      const auto computed_from =
          settled.begin() + static_cast<std::ptrdiff_t>(conditions.size());
      if (std::all_of(settled.begin(), computed_from, [&](TermId term) {
            return terms.IsHeld(term, true);
          })) {
        const auto truths_from =
            computed_from + static_cast<std::ptrdiff_t>(asked.size());
        std::vector<TermValue> each;
        for (auto it = computed_from; it != truths_from; ++it) {
          const auto words = terms.ConstantOf(*it).value();
          each.emplace_back(words.begin(), words.end());
        }
        values.insert(std::move(each));
        std::vector<bool> truth;
        for (auto it = truths_from; it != settled.end(); ++it) {
          truth.push_back(terms.IsHeld(*it, true));
        }
        truths.insert(std::move(truth));
      }
    }

    RandomizeWork work = EndlessWork(kRoomy);
    std::vector<bool> possible(candidates.size(), false);
    std::vector<bool> kept;
    std::set<std::vector<bool>> left = truths;
    for (std::size_t i = 0; i < candidates.size(); ++i) {
      const auto fails = [&](const std::vector<bool>& truth) {
        return !truth[i];
      };
      possible[i] = !std::ranges::all_of(truths, fails);
      kept.push_back(!std::ranges::all_of(left, fails));
      if (kept.back()) {
        std::erase_if(left, fails);
      }
    }
    EXPECT_EQ(PossibleAmong(terms, conditions, candidates, work), possible);
    EXPECT_EQ(
        KeptAmong(terms, conditions, candidates, work),
        truths.empty() ? std::nullopt : std::optional(kept));
    // Taken in one order, in the same again, which asks nothing new, and in
    // others that part from it after each number of steps.
    std::vector<std::size_t> spent;
    for (std::size_t order = 0; order < 2 + candidates.size(); ++order) {
      std::vector<std::size_t> places(candidates.size());
      std::ranges::iota(places, std::size_t{0});
      if (order >= 2) {
        std::ranges::reverse(
            places.begin() + static_cast<std::ptrdiff_t>(order - 2),
            places.end());
      }
      const std::size_t before = work.Spent();
      HeldConditions held(terms, conditions, candidates, work);
      std::set<std::vector<bool>> beside = truths;
      for (const std::size_t place : places) {
        const auto fails = [&](const std::vector<bool>& truth) {
          return !truth[place];
        };
        const bool can = !std::ranges::all_of(beside, fails);
        // One known to hold may be taken without asking.
        if (can && order >= 2 && place % 2 == 0) {
          held.Require(candidates[place]);
        } else {
          EXPECT_EQ(held.Take(candidates[place]), can)
              << place << " in order " << order;
        }
        if (can) {
          std::erase_if(beside, fails);
        }
      }
      spent.push_back(work.Spent() - before);
    }
    // What was worked out before spends what working it out did.
    EXPECT_EQ(spent[0], spent[1]);

    std::optional<std::vector<std::uint64_t>> largest;
    for (const std::vector<TermValue>& each : values) {
      if (!largest.has_value()) {
        largest.emplace(each.size(), 0);
      }
      for (std::size_t i = 0; i < each.size(); ++i) {
        (*largest)[i] = std::max((*largest)[i], each[i].front());
      }
    }
    EXPECT_EQ(LargestOfEach(terms, conditions, asked, work), largest);

    for (const std::size_t budget : {kRoomy, kCramped}) {
      SCOPED_TRACE("budget " + std::to_string(budget));
      RandomizeWork within = EndlessWork(budget);
      // A draw that is checked needs no count, so a small budget may give none.
      const std::optional<Natural> count =
          CountValues(terms, conditions, asked, within);
      if (count.has_value() || budget == kRoomy) {
        EXPECT_EQ(count, Natural{values.size()});
      }
      if (problem >= kProblemsDrawn) {
        continue;
      }
      DrawRng rng{RandomSeed{7}};
      if (values.empty()) {
        EXPECT_FALSE(
            DrawUniformly(terms, conditions, asked, within, rng).has_value());
        continue;
      }
      if (values.size() > kMostWatched) {
        const auto drawn = DrawUniformly(terms, conditions, asked, within, rng);
        EXPECT_TRUE(drawn.has_value() && values.contains(*drawn));
        continue;
      }
      std::map<std::vector<TermValue>, int> times;
      for (std::size_t i = 0; i < kDrawsOfEach * values.size(); ++i) {
        ++times[DrawUniformly(terms, conditions, asked, within, rng).value()];
      }
      EXPECT_EQ(times.size(), values.size());
      for (const auto& [drawn, count] : times) {
        EXPECT_TRUE(values.contains(drawn));
        // Six standard deviations each side of what is expected.
        EXPECT_NEAR(count, kDrawsOfEach, 6 * 12.3);
      }
    }
  }
}

// Six bytes in ascending order are a choice of six numbers out of 256, and one
// of them held splits the choice into those below it and those above.
TEST(ConstraintAnswersTest, ValuesInOrderAreCountedAsAChoice) {
  constexpr std::uint32_t kWidth = 8;
  constexpr std::uint64_t kValues = 6;
  constexpr std::uint64_t kHeld = 3;
  ConstraintTerms terms;
  std::vector<TermId> asked;
  std::vector<TermId> conditions;
  for (std::uint64_t i = 0; i < kValues; ++i) {
    asked.push_back(terms.TermOf(terms.Leaf(kWidth)));
    if (i > 0) {
      conditions.push_back(
          terms.Binary(BinaryOperator::kLess, asked[i - 1], asked[i]));
    }
  }
  const auto choose = [](std::uint64_t from, std::uint64_t taken) {
    std::uint64_t ways = 1;
    for (std::uint64_t i = 0; i < taken; ++i) {
      ways = ways * (from - i) / (i + 1);
    }
    return ways;
  };
  RandomizeWork work = EndlessWork(kRoomy);
  EXPECT_EQ(
      CountValues(terms, conditions, asked, work),
      Natural{choose(256, kValues)});
  conditions.push_back(terms.Equal(asked[kHeld], terms.Number(100, kWidth)));
  EXPECT_EQ(
      CountValues(terms, conditions, asked, work),
      Natural{choose(100, kHeld) * choose(155, kValues - kHeld - 1)});
}

// The ways for bytes to come to a total are added up a byte at a time, and one
// of them held leaves the rest what it does not take.
TEST(ConstraintAnswersTest, ATotalOfBytesIsCountedAsItsWaysAddUp) {
  constexpr std::uint64_t kBytes = 5;
  constexpr std::uint64_t kTotal = 600;
  constexpr std::uint64_t kHeld = 77;
  constexpr std::uint32_t kWidth = 16;
  ConstraintTerms terms;
  std::vector<TermId> asked;
  TermId sum = terms.Number(0, kWidth);
  for (std::uint64_t i = 0; i < kBytes; ++i) {
    asked.push_back(terms.TermOf(terms.Leaf(8)));
    sum = terms.Binary(
        BinaryOperator::kAdd, sum, terms.ZeroExtend(asked.back(), kWidth));
  }
  std::vector<TermId> conditions{
      terms.Equal(sum, terms.Number(kTotal, kWidth))};
  const auto ways = [](std::uint64_t bytes, std::uint64_t total) {
    std::vector<std::uint64_t> reaching(total + 1, 0);
    reaching[0] = 1;
    for (std::uint64_t i = 0; i < bytes; ++i) {
      std::vector<std::uint64_t> next(total + 1, 0);
      for (std::uint64_t at = 0; at <= total; ++at) {
        for (std::uint64_t byte = 0; byte <= std::min(at, std::uint64_t{255});
             ++byte) {
          next[at] += reaching[at - byte];
        }
      }
      reaching = std::move(next);
    }
    return Natural{reaching[total]};
  };
  RandomizeWork work = EndlessWork(kRoomy);
  EXPECT_EQ(CountValues(terms, conditions, asked, work), ways(kBytes, kTotal));
  conditions.push_back(terms.Equal(asked[1], terms.Number(kHeld, 8)));
  EXPECT_EQ(
      CountValues(terms, conditions, asked, work),
      ways(kBytes - 1, kTotal - kHeld));
}

// Each value of one factor leaves the other every number up to a quotient.
TEST(ConstraintAnswersTest, AProductUnderALimitIsCountedAsItsQuotients) {
  constexpr std::uint64_t kLimit = 256;
  constexpr std::uint64_t kLargest = 127;
  constexpr std::uint64_t kHeld = 7;
  constexpr std::uint32_t kFactorWidth = 7;
  constexpr std::uint32_t kWidth = 16;
  ConstraintTerms terms;
  const std::array asked{
      terms.TermOf(terms.Leaf(kFactorWidth)),
      terms.TermOf(terms.Leaf(kFactorWidth))};
  std::vector<TermId> conditions{terms.Not(terms.Binary(
      BinaryOperator::kLess, terms.Number(kLimit, kWidth),
      terms.Binary(
          BinaryOperator::kMultiply, terms.ZeroExtend(asked[0], kWidth),
          terms.ZeroExtend(asked[1], kWidth))))};
  const auto beside = [&](std::uint64_t factor) {
    return 1 + (factor == 0 ? kLargest : std::min(kLargest, kLimit / factor));
  };
  std::uint64_t pairs = 0;
  for (std::uint64_t factor = 0; factor <= kLargest; ++factor) {
    pairs += beside(factor);
  }
  RandomizeWork work = EndlessWork(kRoomy);
  EXPECT_EQ(CountValues(terms, conditions, asked, work), Natural{pairs});
  conditions.push_back(
      terms.Equal(asked[0], terms.Number(kHeld, kFactorWidth)));
  EXPECT_EQ(
      CountValues(terms, conditions, asked, work), Natural{beside(kHeld)});
}

// A sum over ranges beside values that all differ, too many of either to list
// and no diagram of the sum small: ways to share 9890 among eleven, and ways
// to take ten of thirty-two in turn.
TEST(ConstraintAnswersTest, ASumBesideValuesThatDifferIsCounted) {
  constexpr std::uint64_t kShares = 11;
  constexpr std::uint64_t kNames = 10;
  ConstraintTerms terms;
  std::vector<TermId> asked;
  std::vector<TermId> conditions;
  TermId sum = terms.Number(0, 32);
  for (std::uint64_t i = 0; i < kShares; ++i) {
    const TermId share = terms.TermOf(terms.Leaf(32));
    asked.push_back(share);
    conditions.push_back(terms.Not(terms.Binary(
        BinaryOperator::kLessSigned, share, terms.Number(10, 32))));
    conditions.push_back(terms.Not(terms.Binary(
        BinaryOperator::kLessSigned, terms.Number(10000, 32), share)));
    sum = terms.Binary(BinaryOperator::kAdd, sum, share);
  }
  conditions.push_back(terms.Equal(sum, terms.Number(10000, 32)));
  for (std::uint64_t i = 0; i < kNames; ++i) {
    const TermId name = terms.TermOf(terms.Leaf(5));
    for (std::uint64_t j = 0; j < i; ++j) {
      conditions.push_back(terms.Not(terms.Equal(asked[kShares + j], name)));
    }
    asked.push_back(name);
  }

  RandomizeWork work = EndlessWork(kRoomy);
  // The first is (9900 choose 10), compared times ten factorial.
  Natural expected{1};
  Natural orders{1};
  for (std::uint64_t i = 0; i < kShares - 1; ++i) {
    expected = expected * Natural{9900 - i};
    orders = orders * Natural{i + 1};
  }
  for (std::uint64_t i = 0; i < kNames; ++i) {
    expected = expected * Natural{32 - i};
  }
  const auto count = CountValues(terms, conditions, asked, work);
  ASSERT_TRUE(count.has_value());
  EXPECT_EQ(*count * orders, expected);
  DrawRng rng{RandomSeed{8}};
  for (int i = 0; i < 20; ++i) {
    const auto drawn = DrawUniformly(terms, conditions, asked, work, rng);
    ASSERT_TRUE(drawn.has_value());
    std::uint64_t total = 0;
    std::set<std::uint64_t> names;
    for (std::size_t at = 0; at < drawn->size(); ++at) {
      const std::uint64_t word = (*drawn)[at].front();
      if (at < kShares) {
        EXPECT_GE(word, 10U);
        total += word;
      } else {
        names.insert(word);
      }
    }
    EXPECT_EQ(total, 10000U);
    EXPECT_EQ(names.size(), kNames);
  }
}

// Values tied by a tree of relations, each way of tying them made of any number
// of values of any width, and which numbers it allows them.
struct TiedValues {
  std::vector<TermId> values;
  std::vector<TermId> conditions;
};
using Tie = std::function<TiedValues(
    ConstraintTerms& terms, std::uint64_t count, std::uint32_t width)>;

auto Ties() -> std::map<std::string, Tie> {
  // What a sum of any of the values is worked out in.
  constexpr std::uint32_t kSumWidth = 80;
  const auto less = [](ConstraintTerms& terms, TermId a, TermId b) {
    return terms.Binary(BinaryOperator::kLess, a, b);
  };
  const auto at_most = [=](ConstraintTerms& terms, TermId a, TermId b) {
    return terms.Not(less(terms, b, a));
  };
  const auto values = [](ConstraintTerms& terms, std::uint64_t count,
                         std::uint32_t width) {
    TiedValues of;
    for (std::uint64_t i = 0; i < count; ++i) {
      of.values.push_back(terms.TermOf(terms.Leaf(width)));
    }
    return of;
  };
  const auto sum_of = [](ConstraintTerms& terms, std::span<const TermId> of,
                         std::uint64_t weight_step) {
    TermId sum = terms.Number(0, kSumWidth);
    for (std::size_t i = 0; i < of.size(); ++i) {
      sum = terms.Binary(
          BinaryOperator::kAdd, sum,
          terms.Binary(
              BinaryOperator::kMultiply, terms.ZeroExtend(of[i], kSumWidth),
              terms.Number(1 + (i * weight_step), kSumWidth)));
    }
    return sum;
  };
  // Each value and the one after it in `relation`.
  const auto chain = [=](const auto& relation) -> Tie {
    return
        [=](ConstraintTerms& terms, std::uint64_t count, std::uint32_t width) {
          TiedValues of = values(terms, count, width);
          for (std::uint64_t i = 1; i < count; ++i) {
            of.conditions.push_back(
                relation(terms, of.values[i - 1], of.values[i]));
          }
          return of;
        };
  };
  // The sum of the values in `relation` to forty for each.
  const auto total = [=](std::uint64_t weight_step,
                         const auto& relation) -> Tie {
    return
        [=](ConstraintTerms& terms, std::uint64_t count, std::uint32_t width) {
          TiedValues of = values(terms, count, width);
          of.conditions.push_back(relation(
              terms, sum_of(terms, of.values, weight_step),
              terms.Number(40 * count, kSumWidth)));
          return of;
        };
  };
  const auto a_step_apart = [=](ConstraintTerms& terms, TermId a, TermId b) {
    const TermId step = terms.Binary(
        BinaryOperator::kSubtract, terms.ZeroExtend(b, kSumWidth),
        terms.ZeroExtend(a, kSumWidth));
    return terms.And(
        at_most(terms, terms.Number(1, kSumWidth), step),
        at_most(terms, step, terms.Number(6, kSumWidth)));
  };
  const auto unlike = [](ConstraintTerms& terms, TermId a, TermId b) {
    return terms.Not(terms.Equal(a, b));
  };
  // The first half of the values, each beside one of the others that relations
  // of two values tie to it alone.
  using OfTwo = std::function<TermId(ConstraintTerms&, TermId, TermId)>;
  const auto beside = [](ConstraintTerms& terms, TiedValues of,
                         const std::vector<OfTwo>& each) {
    const std::size_t entries = of.values.size() / 2;
    for (std::size_t i = 0; i < entries; ++i) {
      for (const OfTwo& relation : each) {
        of.conditions.push_back(
            relation(terms, of.values[i], of.values[entries + i]));
      }
    }
    return of;
  };
  // Entries that `relation` holds of each and the next.
  const auto entries = [=](const OfTwo& relation,
                           const std::vector<OfTwo>& each) -> Tie {
    return
        [=](ConstraintTerms& terms, std::uint64_t count, std::uint32_t width) {
          TiedValues of = values(terms, count, width);
          for (std::uint64_t i = 1; i < count / 2; ++i) {
            of.conditions.push_back(
                relation(terms, of.values[i - 1], of.values[i]));
          }
          return beside(terms, std::move(of), each);
        };
  };
  // Entries that come to at most ten each.
  const auto entries_of_a_total = [=](const std::vector<OfTwo>& each) -> Tie {
    return
        [=](ConstraintTerms& terms, std::uint64_t count, std::uint32_t width) {
          TiedValues of = values(terms, count, width);
          of.conditions.push_back(at_most(
              terms, sum_of(terms, std::span(of.values).first(count / 2), 0),
              terms.Number(5 * count, kSumWidth)));
          return beside(terms, std::move(of), each);
        };
  };
  const OfTwo above_half = [=](ConstraintTerms& terms, TermId a, TermId b) {
    return at_most(
        terms,
        terms.Binary(
            BinaryOperator::kShiftRight, b, terms.Number(1, terms.WidthOf(b))),
        a);
  };
  const OfTwo within_a_sum = [=](ConstraintTerms& terms, TermId a, TermId b) {
    return at_most(
        terms,
        terms.Binary(
            BinaryOperator::kAdd, terms.ZeroExtend(a, kSumWidth),
            terms.ZeroExtend(b, kSumWidth)),
        terms.Number(18, kSumWidth));
  };
  const OfTwo of_a_named_set = [=](ConstraintTerms& terms, TermId a, TermId b) {
    const std::array sets{
        ValueSet{{{.low = 1, .high = 5}, {.low = 8, .high = 9}}},
        ValueSet::Of({.low = 4, .high = 12}),
        ValueSet::Of({.low = 0, .high = 5})};
    TermId all = terms.Bool(true);
    for (std::size_t i = 0; i < sets.size(); ++i) {
      all = terms.And(
          all, terms.Or(
                   terms.Not(terms.Equal(b, terms.Number(i, terms.WidthOf(b)))),
                   terms.IsAmong(a, sets.at(i))));
    }
    return all;
  };
  const OfTwo from_it_to_its_double = [=](ConstraintTerms& terms, TermId a,
                                          TermId b) {
    return terms.And(at_most(terms, a, b), above_half(terms, a, b));
  };
  const OfTwo at_most_signed = [](ConstraintTerms& terms, TermId a, TermId b) {
    return terms.Not(terms.Binary(BinaryOperator::kLessSigned, b, a));
  };
  const OfTwo of_a_named_set_only = [=](ConstraintTerms& terms, TermId a,
                                        TermId b) {
    return terms.And(
        less(terms, b, terms.Number(3, terms.WidthOf(b))),
        of_a_named_set(terms, a, b));
  };
  const OfTwo above_signed_half = [](ConstraintTerms& terms, TermId a,
                                     TermId b) {
    return terms.Not(terms.Binary(
        BinaryOperator::kLessSigned, a,
        terms.Binary(
            BinaryOperator::kShiftRightSigned, b,
            terms.Number(1, terms.WidthOf(b)))));
  };
  const OfTwo of_one_of_many_sets = [=](ConstraintTerms& terms, TermId a,
                                        TermId b) {
    TermId all = terms.Bool(true);
    for (std::uint64_t i = 0; i < 16; ++i) {
      const ValueSet set{
          {{.low = 0, .high = i / 2}, {.low = (i / 2) + 2, .high = i + 3}}};
      all = terms.And(
          all, terms.Or(
                   terms.Not(terms.Equal(b, terms.Number(i, terms.WidthOf(b)))),
                   terms.IsAmong(a, i < 13 ? set : ValueSet::Of(i))));
    }
    return all;
  };
  const OfTwo above_third = [=](ConstraintTerms& terms, TermId a, TermId b) {
    return at_most(
        terms,
        terms.Binary(
            BinaryOperator::kDivide, b, terms.Number(3, terms.WidthOf(b))),
        a);
  };
  const OfTwo up_by_a_few = [=](ConstraintTerms& terms, TermId a, TermId b) {
    return at_most(
        terms, terms.ZeroExtend(b, kSumWidth),
        terms.Binary(
            BinaryOperator::kAdd, terms.ZeroExtend(a, kSumWidth),
            terms.Number(3, kSumWidth)));
  };
  return {
      {"in order each up to its double",
       entries(at_most, {from_it_to_its_double})},
      {"in order each of a set another must name",
       entries(at_most, {of_a_named_set_only})},
      {"in signed order above signed halves",
       entries(at_most_signed, {above_signed_half})},
      {"in signed order above signed halves within an unsigned sum",
       entries(at_most_signed, {above_signed_half, within_a_sum})},
      {"in order each of one of many sets another names",
       entries(at_most, {of_one_of_many_sets})},
      {"in order above thirds", entries(at_most, {above_third})},
      {"up by a few above halves", entries(up_by_a_few, {above_half})},
      {"up by a few each of a set another names",
       entries(up_by_a_few, {of_a_named_set})},
      {"in order above halves", entries(at_most, {above_half})},
      {"in order above halves within a sum",
       entries(at_most, {above_half, within_a_sum})},
      {"in order each of a set another names",
       entries(at_most, {of_a_named_set})},
      {"in order above halves of a set another names",
       entries(at_most, {above_half, of_a_named_set})},
      {"steps apart above halves", entries(a_step_apart, {above_half})},
      {"unlike above halves within a sum",
       entries(unlike, {above_half, within_a_sum})},
      {"at most a total above halves", entries_of_a_total({above_half})},
      {"at most a total of a set another names within a sum",
       entries_of_a_total({of_a_named_set, within_a_sum})},
      {"in order", chain(less)},
      {"in order or equal", chain(at_most)},
      {"steps apart", chain(a_step_apart)},
      {"multiples in order",
       [=](ConstraintTerms& terms, std::uint64_t count, std::uint32_t width) {
         TiedValues of = chain(less)(terms, count, width);
         for (const TermId value : of.values) {
           of.conditions.push_back(
               terms.Equal(terms.Slice(value, 0, 2), terms.Number(1, 2)));
         }
         return of;
       }},
      {"below the first",
       [=](ConstraintTerms& terms, std::uint64_t count, std::uint32_t width) {
         TiedValues of = values(terms, count, width);
         for (std::uint64_t i = 1; i < count; ++i) {
           of.conditions.push_back(
               less(terms, of.values[i], of.values.front()));
         }
         return of;
       }},
      {"at most a total", total(0, at_most)},
      {"a total", total(
                      0, [](ConstraintTerms& terms, TermId a,
                            TermId b) { return terms.Equal(a, b); })},
      {"not a total",
       total(
           0, [](ConstraintTerms& terms, TermId a,
                 TermId b) { return terms.Not(terms.Equal(a, b)); })},
      {"at least a total",
       total(
           0, [=](ConstraintTerms& terms, TermId a,
                  TermId b) { return at_most(terms, b, a); })},
      {"at most a weighted total", total(3, at_most)},
      {"at most a total of multiples",
       [=](ConstraintTerms& terms, std::uint64_t count, std::uint32_t width) {
         TiedValues of = total(0, at_most)(terms, count, width);
         for (const TermId value : of.values) {
           of.conditions.push_back(terms.Equal(
               terms.Binary(
                   BinaryOperator::kAnd, value, terms.Number(6, width)),
               terms.Number(2, width)));
         }
         return of;
       }},
      {"at most a total of numbers apart",
       [=](ConstraintTerms& terms, std::uint64_t count, std::uint32_t width) {
         TiedValues of = total(0, at_most)(terms, count, width);
         for (const TermId value : of.values) {
           of.conditions.push_back(terms.IsAmong(
               value, ValueSet{
                          {{.low = 0, .high = 1},
                           {.low = 5, .high = 5},
                           {.low = 9, .high = 12},
                           {.low = 14, .high = 14}}}));
         }
         return of;
       }},
      {"half of them small",
       [=](ConstraintTerms& terms, std::uint64_t count, std::uint32_t width) {
         TiedValues of = values(terms, count, width);
         TermId small = terms.Number(0, 32);
         for (const TermId value : of.values) {
           small = terms.Binary(
               BinaryOperator::kAdd, small,
               terms.ZeroExtend(
                   less(terms, value, terms.Number(10, width)), 32));
         }
         of.conditions.push_back(
             terms.Equal(small, terms.Number(count / 2, 32)));
         return of;
       }},
      // The even ones are where regions begin and the odd ones how long each
      // is.
      {"regions in order",
       [=](ConstraintTerms& terms, std::uint64_t count, std::uint32_t width) {
         TiedValues of = values(terms, count, width);
         const auto end_of = [&](std::uint64_t region) {
           return terms.Binary(
               BinaryOperator::kAdd,
               terms.ZeroExtend(of.values[2 * region], kSumWidth),
               terms.ZeroExtend(of.values[(2 * region) + 1], kSumWidth));
         };
         for (std::uint64_t i = 0; i < count / 2; ++i) {
           of.conditions.push_back(terms.IsAmong(
               of.values[(2 * i) + 1], ValueSet::Of({.low = 1, .high = 5})));
           of.conditions.push_back(at_most(
               terms, end_of(i),
               2 * (i + 1) < count
                   ? terms.ZeroExtend(of.values[2 * (i + 1)], kSumWidth)
                   : terms.Number(
                         ~std::uint64_t{0} >> (64 - width), kSumWidth)));
         }
         return of;
       }},
  };
}

// Values that must all differ, said at once or pair by pair, and what else ties
// them.
auto TiesOfUnlike() -> std::map<std::string, Tie> {
  using OfTwo = std::function<TermId(ConstraintTerms&, TermId, TermId)>;
  const auto values = [](ConstraintTerms& terms, std::uint64_t count,
                         std::uint32_t width) {
    TiedValues of;
    for (std::uint64_t i = 0; i < count; ++i) {
      of.values.push_back(terms.TermOf(terms.Leaf(width)));
    }
    return of;
  };
  // Values all of which differ, the ones side by side from every `step`th on in
  // `relation`.
  const auto in_line = [=](const OfTwo& relation, std::uint64_t step) -> Tie {
    return
        [=](ConstraintTerms& terms, std::uint64_t count, std::uint32_t width) {
          TiedValues of = values(terms, count, width);
          for (std::uint64_t i = 1; i < count; ++i) {
            if (i % step != 0) {
              of.conditions.push_back(
                  relation(terms, of.values[i - 1], of.values[i]));
            }
          }
          of.conditions.push_back(terms.AllDifferent(of.values));
          return of;
        };
  };
  // Three in four of the values all differ, and each of the others is in
  // `relation` to one of them.
  const auto beside = [=](const OfTwo& relation) -> Tie {
    return
        [=](ConstraintTerms& terms, std::uint64_t count, std::uint32_t width) {
          TiedValues of = values(terms, count, width);
          const std::uint64_t differing = count - (count / 4);
          of.conditions.push_back(
              terms.AllDifferent(std::span(of.values).first(differing)));
          for (std::uint64_t i = differing; i < count; ++i) {
            of.conditions.push_back(
                relation(terms, of.values[i - differing], of.values[i]));
          }
          return of;
        };
  };
  const OfTwo at_most = [](ConstraintTerms& terms, TermId a, TermId b) {
    return terms.Not(terms.Binary(BinaryOperator::kLess, b, a));
  };
  const OfTwo at_most_signed = [](ConstraintTerms& terms, TermId a, TermId b) {
    return terms.Not(terms.Binary(BinaryOperator::kLessSigned, b, a));
  };
  const OfTwo at_least = [=](ConstraintTerms& terms, TermId a, TermId b) {
    return at_most(terms, b, a);
  };
  const auto above_by = [](ConstraintTerms& terms, TermId a, std::uint64_t by) {
    const std::uint32_t width = terms.WidthOf(a) + 1;
    return terms.Binary(
        BinaryOperator::kAdd, terms.ZeroExtend(a, width),
        terms.Number(by, width));
  };
  const OfTwo a_step_above = [=](ConstraintTerms& terms, TermId a, TermId b) {
    return at_most(
        terms, above_by(terms, a, 3),
        terms.ZeroExtend(b, terms.WidthOf(b) + 1));
  };
  const OfTwo at_most_a_few_above = [=](ConstraintTerms& terms, TermId a,
                                        TermId b) {
    return at_most(
        terms, terms.ZeroExtend(b, terms.WidthOf(b) + 1),
        above_by(terms, a, 3));
  };
  const OfTwo one_is_small = [](ConstraintTerms& terms, TermId a, TermId b) {
    const auto small = [&](TermId of) {
      return terms.Binary(
          BinaryOperator::kLess, of, terms.Number(5, terms.WidthOf(of)));
    };
    return terms.Or(small(a), small(b));
  };
  return {
      {"all unlike",
       [=](ConstraintTerms& terms, std::uint64_t count, std::uint32_t width) {
         TiedValues of = values(terms, count, width);
         of.conditions.push_back(terms.AllDifferent(of.values));
         return of;
       }},
      {"each two unlike",
       [=](ConstraintTerms& terms, std::uint64_t count, std::uint32_t width) {
         TiedValues of = values(terms, count, width);
         for (std::uint64_t i = 0; i < count; ++i) {
           for (std::uint64_t j = 0; j < i; ++j) {
             of.conditions.push_back(
                 terms.Not(terms.Equal(of.values[i], of.values[j])));
           }
         }
         return of;
       }},
      {"all unlike in order or equal", in_line(at_most, ~std::uint64_t{0})},
      {"all unlike in signed order or equal",
       in_line(at_most_signed, ~std::uint64_t{0})},
      {"all unlike in falling order or equal",
       in_line(at_least, ~std::uint64_t{0})},
      {"all unlike in two lines", in_line(at_most, 2)},
      {"all unlike each a step above the last",
       in_line(a_step_above, ~std::uint64_t{0})},
      {"all unlike each at most a few above the last",
       in_line(at_most_a_few_above, ~std::uint64_t{0})},
      // The first is read as unsigned and the others as signed, so a number
      // may be two integers.
      {"all unlike in falling order read either way",
       [=](ConstraintTerms& terms, std::uint64_t count, std::uint32_t width) {
         TiedValues of = values(terms, count, width);
         const auto whole = [&](std::uint64_t i) {
           return i == 0 ? terms.ZeroExtend(of.values[i], 2 * width)
                         : terms.SignExtend(of.values[i], 2 * width);
         };
         for (std::uint64_t i = 1; i < count; ++i) {
           of.conditions.push_back(
               at_most_signed(terms, whole(i), whole(i - 1)));
         }
         of.conditions.push_back(terms.AllDifferent(of.values));
         return of;
       }},
      // The second is the same integer read as unsigned, as the first is, and
      // as signed, as the rest are, so each two side by side are read alike and
      // the first and the last are not.
      {"all unlike in falling order read either way by their neighbors",
       [=](ConstraintTerms& terms, std::uint64_t count, std::uint32_t width) {
         TiedValues of = values(terms, count, width);
         of.conditions.push_back(terms.Binary(
             BinaryOperator::kLess, of.values[1],
             terms.Number(std::uint64_t{1} << (width - 1), width)));
         of.conditions.push_back(at_least(terms, of.values[0], of.values[1]));
         for (std::uint64_t i = 2; i < count; ++i) {
           of.conditions.push_back(
               at_most_signed(terms, of.values[i], of.values[i - 1]));
         }
         of.conditions.push_back(terms.AllDifferent(of.values));
         return of;
       }},
      {"all unlike the first the least",
       [=](ConstraintTerms& terms, std::uint64_t count, std::uint32_t width) {
         TiedValues of = values(terms, count, width);
         for (std::uint64_t i = 1; i < count; ++i) {
           of.conditions.push_back(
               at_most(terms, of.values.front(), of.values[i]));
         }
         of.conditions.push_back(terms.AllDifferent(of.values));
         return of;
       }},
      // The values of one half of the numbers differ from those of the other
      // whatever is said of them.
      {"all unlike in order in either half",
       [=](ConstraintTerms& terms, std::uint64_t count, std::uint32_t width) {
         TiedValues of = values(terms, count, width);
         const TermId middle =
             terms.Number(std::uint64_t{1} << (width - 1), width);
         for (std::uint64_t i = 0; i < count; ++i) {
           const TermId low =
               terms.Binary(BinaryOperator::kLess, of.values[i], middle);
           of.conditions.push_back(i % 2 == 0 ? low : terms.Not(low));
           if (i >= 2) {
             of.conditions.push_back(
                 at_most(terms, of.values[i - 2], of.values[i]));
           }
         }
         of.conditions.push_back(terms.AllDifferent(of.values));
         return of;
       }},
      {"unlike and at most others", beside(at_most)},
      {"unlike and at most others as signed", beside(at_most_signed)},
      {"unlike and small where others are not", beside(one_is_small)},
  };
}

// Values the products of which with one another are some numbers, and what else
// ties them.
auto TiesOfProducts() -> std::map<std::string, Tie> {
  using OfTwo = std::function<TermId(ConstraintTerms&, TermId, TermId)>;
  using OfOne = std::function<TermId(ConstraintTerms&, TermId)>;
  // The number `number` is in the bits `of` has.
  const auto number = [](ConstraintTerms& terms, std::int64_t number,
                         TermId of) {
    const std::uint32_t width = terms.WidthOf(of);
    return terms.Number(
        static_cast<std::uint64_t>(number) &
            (~std::uint64_t{0} >> (64 - width)),
        width);
  };
  const auto values = [](ConstraintTerms& terms, std::uint64_t count,
                         std::uint32_t width) {
    TiedValues of;
    for (std::uint64_t i = 0; i < count; ++i) {
      of.values.push_back(terms.TermOf(terms.Leaf(width)));
    }
    return of;
  };
  const OfTwo at_most = [](ConstraintTerms& terms, TermId a, TermId b) {
    return terms.Not(terms.Binary(BinaryOperator::kLess, b, a));
  };
  const OfTwo unlike = [](ConstraintTerms& terms, TermId a, TermId b) {
    return terms.Not(terms.Equal(a, b));
  };
  const OfTwo at_most_signed = [](ConstraintTerms& terms, TermId a, TermId b) {
    return terms.Not(terms.Binary(BinaryOperator::kLessSigned, b, a));
  };
  const OfOne whole = [](ConstraintTerms& terms, TermId of) {
    return terms.ZeroExtend(of, 2 * terms.WidthOf(of));
  };
  const OfOne whole_signed = [](ConstraintTerms& terms, TermId of) {
    return terms.SignExtend(of, 2 * terms.WidthOf(of));
  };
  const OfOne as_it_is = [](ConstraintTerms&, TermId of) { return of; };
  const OfTwo near = [=](ConstraintTerms& terms, TermId a, TermId b) {
    const TermId apart = terms.Binary(
        BinaryOperator::kSubtract, whole(terms, a), whole(terms, b));
    return at_most(
        terms,
        terms.Binary(BinaryOperator::kAdd, apart, number(terms, 2, apart)),
        number(terms, 4, apart));
  };
  // The product of two values, each made wider as `widen` does and moved up by
  // `more`, being as `relation` asks.
  const auto product = [=](const OfOne& widen, std::int64_t more,
                           const OfOne& relation) -> OfTwo {
    return [=](ConstraintTerms& terms, TermId a, TermId b) {
      const auto factor = [&](TermId of) {
        const TermId wide = widen(terms, of);
        return terms.Binary(
            BinaryOperator::kAdd, wide, number(terms, more, wide));
      };
      return relation(
          terms, terms.Binary(BinaryOperator::kMultiply, factor(a), factor(b)));
    };
  };
  const auto up_to = [=](std::int64_t limit) -> OfOne {
    return [=](ConstraintTerms& terms, TermId of) {
      return at_most(terms, of, number(terms, limit, of));
    };
  };
  const auto from = [=](std::int64_t limit) -> OfOne {
    return [=](ConstraintTerms& terms, TermId of) {
      return at_most(terms, number(terms, limit, of), of);
    };
  };
  const auto among = [](const ValueSet& numbers) -> OfOne {
    return [=](ConstraintTerms& terms, TermId of) {
      return terms.IsAmong(of, numbers);
    };
  };
  const OfOne above_signed = [=](ConstraintTerms& terms, TermId of) {
    return terms.Binary(BinaryOperator::kLessSigned, number(terms, -6, of), of);
  };
  const OfTwo limited = product(whole, 0, up_to(20));
  const OfTwo within_a_sum = [=](ConstraintTerms& terms, TermId a, TermId b) {
    const TermId sum =
        terms.Binary(BinaryOperator::kAdd, whole(terms, a), whole(terms, b));
    return at_most(terms, sum, number(terms, 12, sum));
  };
  // The first half of the values in `line` each to the next, and each of them
  // in every one of `each` to one of the others.
  const auto entries = [=](const OfTwo& line,
                           const std::vector<OfTwo>& each) -> Tie {
    return [=](ConstraintTerms& terms, std::uint64_t count,
               std::uint32_t width) {
      TiedValues of = values(terms, count, width);
      for (std::uint64_t i = 0; i < count / 2; ++i) {
        if (i > 0) {
          of.conditions.push_back(line(terms, of.values[i - 1], of.values[i]));
        }
        for (const OfTwo& relation : each) {
          of.conditions.push_back(
              relation(terms, of.values[i], of.values[(count / 2) + i]));
        }
      }
      return of;
    };
  };
  return {
      {"products at most a limit in order", entries(at_most, {limited})},
      {"products at most a limit near each other", entries(near, {limited})},
      {"products at most a limit unlike the last", entries(unlike, {limited})},
      {"products at most a limit in a chain", entries(limited, {limited})},
      {"products at least a limit in order",
       entries(at_most, {product(whole, 0, from(20))})},
      {"products between limits in order",
       entries(
           at_most,
           {product(whole, 0, from(7)), product(whole, 0, up_to(30))})},
      {"products that are a number in order",
       entries(at_most, {product(whole, 0, among(ValueSet::Of(12)))})},
      {"products that are zero in order",
       entries(at_most, {product(whole, 0, among(ValueSet::Of(0)))})},
      {"products of some numbers in order",
       entries(
           at_most, {product(
                        whole, 0,
                        among(
                            ValueSet{
                                {{.low = 0, .high = 0},
                                 {.low = 5, .high = 9},
                                 {.low = 24, .high = 40}}}))})},
      {"products of factors moved up in order",
       entries(at_most, {product(whole, 3, up_to(40))})},
      {"products of factors moved down in order",
       entries(at_most, {product(whole, -5, up_to(40))})},
      {"products of signed factors in order",
       entries(at_most_signed, {product(whole_signed, 0, above_signed)})},
      {"products of signed factors moved up in order",
       entries(at_most_signed, {product(whole_signed, 2, above_signed)})},
      {"products of signed factors in unsigned order",
       entries(at_most, {product(whole_signed, 0, above_signed)})},
      {"products that wrap in order",
       entries(at_most, {product(as_it_is, 0, up_to(3))})},
      {"products that wrap of factors moved up in order",
       entries(at_most, {product(as_it_is, 5, from(9))})},
      {"products at most a limit and sums in order",
       entries(at_most, {limited, within_a_sum})},
      {"products with one factor at most a limit",
       [=](ConstraintTerms& terms, std::uint64_t count, std::uint32_t width) {
         TiedValues of = values(terms, count, width);
         for (std::uint64_t i = 1; i < count; ++i) {
           of.conditions.push_back(
               limited(terms, of.values.front(), of.values[i]));
         }
         return of;
       }},
      {"products at most a limit of parts of a total",
       [=](ConstraintTerms& terms, std::uint64_t count, std::uint32_t width) {
         constexpr std::uint32_t kSumWidth = 80;
         TiedValues of = values(terms, count, width);
         TermId sum = terms.Number(0, kSumWidth);
         for (std::uint64_t i = 0; i < count / 2; ++i) {
           sum = terms.Binary(
               BinaryOperator::kAdd, sum,
               terms.ZeroExtend(of.values[i], kSumWidth));
           of.conditions.push_back(
               limited(terms, of.values[i], of.values[(count / 2) + i]));
         }
         of.conditions.push_back(
             at_most(terms, sum, terms.Number(5 * count, kSumWidth)));
         return of;
       }},
      {"products at most a limit of factors all unlike",
       [=](ConstraintTerms& terms, std::uint64_t count, std::uint32_t width) {
         TiedValues of = values(terms, count, width);
         const std::uint64_t differing = count - (count / 4);
         of.conditions.push_back(
             terms.AllDifferent(std::span(of.values).first(differing)));
         for (std::uint64_t i = differing; i < count; ++i) {
           of.conditions.push_back(
               limited(terms, of.values[i - differing], of.values[i]));
         }
         return of;
       }},
  };
}

// Whether every condition on the values holds where each is what `held` gives.
auto Holds(
    ConstraintTerms& terms, const TiedValues& of,
    std::span<const std::uint64_t> held, std::uint32_t width) -> bool {
  LeafTerms by;
  for (std::size_t i = 0; i < held.size(); ++i) {
    by.emplace(
        terms.LeavesRead(std::span(&of.values[i], 1)).front(),
        terms.Number(held[i], width));
  }
  std::vector<TermId> settled = of.conditions;
  std::vector<TermId*> places;
  for (TermId& term : settled) {
    places.push_back(&term);
  }
  terms.Substitute(places, by);
  return std::ranges::all_of(
      settled, [&](TermId term) { return terms.IsHeld(term, true); });
}

// However the values are tied, and whichever of them are asked for, the count
// is how many ways trying each finds, and every one of those is drawn.
TEST(ConstraintAnswersTest, ValuesTiedByATreeAreCountedAsTryingEachDoes) {
  constexpr std::uint64_t kCount = 4;
  constexpr std::uint32_t kWidth = 4;
  constexpr std::uint64_t kAssignments = std::uint64_t{1} << (kCount * kWidth);
  std::map<std::string, Tie> ties = Ties();
  ties.merge(TiesOfUnlike());
  ties.merge(TiesOfProducts());
  for (const auto& [name, tie] : ties) {
    ConstraintTerms terms;
    const TiedValues of = tie(terms, kCount, kWidth);
    std::vector<std::vector<std::uint64_t>> legal;
    for (std::uint64_t at = 0; at < kAssignments; ++at) {
      std::vector<std::uint64_t> held;
      for (std::uint64_t i = 0; i < kCount; ++i) {
        held.push_back((at >> (i * kWidth)) & 15U);
      }
      if (Holds(terms, of, held, kWidth)) {
        legal.push_back(std::move(held));
      }
    }
    for (std::uint64_t which = 1; which < (1U << kCount); ++which) {
      SCOPED_TRACE(name + ", asked " + std::to_string(which));
      std::vector<TermId> asked;
      for (std::uint64_t i = 0; i < kCount; ++i) {
        if (((which >> i) & 1U) != 0) {
          asked.push_back(of.values[i]);
        }
      }
      std::set<std::vector<TermValue>> values;
      for (const std::vector<std::uint64_t>& held : legal) {
        std::vector<TermValue> each;
        for (std::uint64_t i = 0; i < kCount; ++i) {
          if (((which >> i) & 1U) != 0) {
            each.push_back({held[i]});
          }
        }
        values.insert(std::move(each));
      }
      RandomizeWork work = EndlessWork(kRoomy);
      EXPECT_EQ(
          CountValues(terms, of.conditions, asked, work),
          Natural{values.size()});
      DrawRng rng{RandomSeed{21}};
      for (int i = 0; i < 100; ++i) {
        const auto drawn =
            DrawUniformly(terms, of.conditions, asked, work, rng);
        ASSERT_EQ(drawn.has_value(), !values.empty());
        EXPECT_TRUE(!drawn.has_value() || values.contains(*drawn));
      }
    }
  }
}

// The same of values tied at random: a few of up to four bits, read as signed
// or not, each of a set of its own, in sums of any multiples of them or in
// products of two such sums, that wrap or do not, compared in any way with a
// number, and in half of the problems some of them, all of one width then,
// having to differ.
TEST(ConstraintAnswersTest, ValuesTiedAtRandomAreCountedAsTryingEachDoes) {
  constexpr int kProblems = 400;
  DrawRng choice{RandomSeed{23}};
  const auto below = [&](std::uint64_t bound) {
    return DrawBelow(choice, bound);
  };
  struct Value {
    TermId term;
    std::uint32_t width = 0;
    bool is_signed = false;
    std::vector<std::uint64_t> numbers;
  };
  const auto low_bits = [](std::uint64_t number, std::uint32_t width) {
    return number & (~std::uint64_t{0} >> (64 - width));
  };
  const auto as_signed = [&](std::uint64_t number, std::uint32_t width) {
    const std::uint64_t top = std::uint64_t{1} << (width - 1);
    return (low_bits(number, width) ^ top) - top;
  };
  for (int problem = 0; problem < kProblems; ++problem) {
    SCOPED_TRACE(problem);
    ConstraintTerms terms;
    std::vector<Value> values;
    std::vector<TermId> conditions;
    // Whether each condition holds of a number for each value.
    std::vector<std::function<bool(std::span<const std::uint64_t>)>> holds;
    const bool some_differ = problem % 2 != 0;
    const auto add_value = [&] {
      Value value{
          .term = {},
          .width = some_differ ? 3 : 1 + static_cast<std::uint32_t>(below(4)),
          .is_signed = below(2) == 0,
          .numbers = {}};
      value.term = terms.TermOf(terms.Leaf(value.width));
      const std::uint64_t kept_of_four = 1 + below(4);
      ValueSet numbers;
      for (std::uint64_t i = 0; i < (1U << value.width); ++i) {
        if (below(4) < kept_of_four) {
          value.numbers.push_back(i);
          numbers = numbers | ValueSet::Of(i);
        }
      }
      conditions.push_back(terms.IsAmong(value.term, numbers));
      values.push_back(std::move(value));
    };
    add_value();
    for (std::uint64_t relations = 1 + below(some_differ ? 2 : 3);
         relations > 0; --relations) {
      std::vector<std::size_t> read{below(values.size())};
      for (std::uint64_t more = 1 + below(2); more > 0; --more) {
        read.push_back(values.size());
        add_value();
      }
      const auto width = 4 + static_cast<std::uint32_t>(below(6));
      const bool multiplied = read.size() == 2 && below(2) == 0;
      const std::uint64_t moved =
          multiplied ? low_bits(below(9) - 4, width) : 0;
      TermId sum = terms.Number(multiplied ? 1 : 0, width);
      std::vector<std::uint64_t> times;
      for (const std::size_t i : read) {
        times.push_back(low_bits(below(3) == 0 ? below(9) - 4 : 1, width));
        const TermId term = values[i].term;
        TermId whole = term;
        if (values[i].width != width) {
          whole = values[i].is_signed ? terms.SignExtend(term, width)
                                      : terms.ZeroExtend(term, width);
        }
        const TermId added = terms.Binary(
            BinaryOperator::kMultiply, whole,
            terms.Number(times.back(), width));
        sum = multiplied ? terms.Binary(
                               BinaryOperator::kMultiply, sum,
                               terms.Binary(
                                   BinaryOperator::kAdd, added,
                                   terms.Number(moved, width)))
                         : terms.Binary(BinaryOperator::kAdd, sum, added);
      }
      const std::uint64_t to = low_bits(below(28) - 6, width);
      const TermId bound = terms.Number(to, width);
      const std::array comparisons{
          terms.Equal(sum, bound), terms.Not(terms.Equal(sum, bound)),
          terms.Binary(BinaryOperator::kLess, sum, bound),
          terms.Binary(BinaryOperator::kLessSigned, sum, bound)};
      const std::size_t which = below(comparisons.size());
      conditions.push_back(comparisons.at(which));
      holds.emplace_back([=, &values](std::span<const std::uint64_t> held) {
        std::uint64_t of = multiplied ? 1 : 0;
        for (std::size_t i = 0; i < read.size(); ++i) {
          const Value& value = values[read[i]];
          const std::uint64_t number = held[read[i]];
          const std::uint64_t added =
              times[i] *
              (value.is_signed ? as_signed(number, value.width) : number);
          of = multiplied ? of * (added + moved) : of + added;
        }
        of = low_bits(of, width);
        const std::array results{
            of == to, of != to, of < to,
            static_cast<std::int64_t>(as_signed(of, width)) <
                static_cast<std::int64_t>(as_signed(to, width))};
        return results.at(which);
      });
    }
    if (some_differ) {
      add_value();
      std::vector<TermId> differing;
      std::vector<std::size_t> places;
      for (std::size_t i = 0; i < values.size(); ++i) {
        if (below(4) != 0) {
          differing.push_back(values[i].term);
          places.push_back(i);
        }
      }
      conditions.push_back(terms.AllDifferent(differing));
      holds.emplace_back([=](std::span<const std::uint64_t> held) {
        std::set<std::uint64_t> taken;
        return std::ranges::all_of(places, [&](std::size_t place) {
          return taken.insert(held[place]).second;
        });
      });
    }
    std::vector<TermId> asked;
    std::vector<std::size_t> asked_at;
    for (std::size_t i = 0; i < values.size(); ++i) {
      if (i == 0 || below(5) != 0) {
        asked.push_back(values[i].term);
        asked_at.push_back(i);
      }
    }
    std::set<std::vector<TermValue>> legal;
    std::vector<std::uint64_t> held;
    const std::function<void()> try_each = [&] {
      if (held.size() < values.size()) {
        for (const std::uint64_t number : values[held.size()].numbers) {
          held.push_back(number);
          try_each();
          held.pop_back();
        }
        return;
      }
      if (std::ranges::all_of(
              holds, [&](const auto& each) { return each(held); })) {
        std::vector<TermValue> found;
        for (const std::size_t i : asked_at) {
          found.push_back({held[i]});
        }
        legal.insert(std::move(found));
      }
    };
    try_each();
    RandomizeWork work = EndlessWork(kRoomy);
    EXPECT_EQ(
        CountValues(terms, conditions, asked, work), Natural{legal.size()});
    DrawRng rng{RandomSeed{24}};
    for (int i = 0; i < 10; ++i) {
      const auto drawn = DrawUniformly(terms, conditions, asked, work, rng);
      ASSERT_EQ(drawn.has_value(), !legal.empty());
      EXPECT_TRUE(!drawn.has_value() || legal.contains(*drawn));
    }
  }
}

// Two sums of the same values that no count takes together: draws are made
// where the one of fewer solutions holds, whichever is written first, so that
// most of them hold for the other too.
TEST(ConstraintAnswersTest, OfTwoSumsTheOneOfFewerSolutionsIsCounted) {
  constexpr std::uint64_t kCount = 20;
  constexpr std::uint32_t kWidth = 24;
  constexpr std::size_t kLittle = 512;
  for (const bool fewer_last : {false, true}) {
    SCOPED_TRACE(fewer_last ? "fewer last" : "fewer first");
    ConstraintTerms terms;
    std::vector<TermId> values;
    std::vector<TermId> conditions;
    TermId sum = terms.Number(0, kWidth);
    TermId weighted = terms.Number(0, kWidth);
    for (std::uint64_t i = 0; i < kCount; ++i) {
      values.push_back(terms.TermOf(terms.Leaf(8)));
      conditions.push_back(
          terms.IsAmong(values.back(), ValueSet::Of({.low = 1, .high = 200})));
      const TermId whole = terms.ZeroExtend(values.back(), kWidth);
      sum = terms.Binary(BinaryOperator::kAdd, sum, whole);
      weighted = terms.Binary(
          BinaryOperator::kAdd, weighted,
          terms.Binary(
              BinaryOperator::kMultiply, whole, terms.Number(i + 1, kWidth)));
    }
    std::array sums{
        terms.Binary(
            BinaryOperator::kLess, weighted,
            terms.Number(10 * kCount * (kCount + 1), kWidth)),
        terms.Binary(
            BinaryOperator::kLess, sum, terms.Number(50 * kCount, kWidth))};
    if (fewer_last) {
      std::ranges::reverse(sums);
    }
    conditions.insert(conditions.end(), sums.begin(), sums.end());
    RandomizeWork work = EndlessWork(std::size_t{1} << 18U);
    DrawRng rng{RandomSeed{25}};
    constexpr std::size_t kDraws = 20;
    ValuesToDraw to_draw(terms, conditions, values, work);
    const std::size_t found = work.Spent();
    for (std::size_t i = 0; i < kDraws; ++i) {
      const auto drawn = to_draw.Draw(rng, work);
      ASSERT_TRUE(drawn.has_value());
      EXPECT_TRUE(drawn->uniform);
    }
    EXPECT_LT((work.Spent() - found) / kDraws, kLittle);
  }
}

// Values two relations of each other tie to their neighbours, or that all
// differ, and that a total ties once more.
auto TotalsOfTiedValues() -> std::map<std::string, Tie> {
  constexpr std::uint32_t kSumWidth = 40;
  using Condition = std::function<TermId(
      ConstraintTerms&, const std::vector<TermId>&, std::uint32_t width)>;
  // Values the relations `tied` gives hold of, of which `total` is asked too.
  const auto both = [](const auto& tied, const Condition& total) -> Tie {
    return
        [=](ConstraintTerms& terms, std::uint64_t count, std::uint32_t width) {
          TiedValues of;
          for (std::uint64_t i = 0; i < count; ++i) {
            of.values.push_back(terms.TermOf(terms.Leaf(width)));
          }
          tied(terms, of.values, of.conditions);
          of.conditions.push_back(total(terms, of.values, width));
          return of;
        };
  };
  // What `relation` says of each value, extended, and the next.
  const auto each_two = [](const auto& relation) {
    return [=](ConstraintTerms& terms, const std::vector<TermId>& values,
               std::vector<TermId>& conditions) {
      for (std::size_t i = 1; i < values.size(); ++i) {
        conditions.push_back(relation(terms, values[i - 1], values[i]));
      }
    };
  };
  const auto wide = [](ConstraintTerms& terms, TermId value) {
    return terms.ZeroExtend(value, kSumWidth);
  };
  const auto plus = [](ConstraintTerms& terms, TermId a, std::uint64_t by) {
    return terms.Binary(
        BinaryOperator::kAdd, a, terms.Number(by, terms.WidthOf(a)));
  };
  const auto at_most = [](ConstraintTerms& terms, TermId a, TermId b) {
    return terms.Not(terms.Binary(BinaryOperator::kLess, b, a));
  };
  const auto rises = each_two(at_most);
  const auto rises_more =
      each_two([](ConstraintTerms& terms, TermId a, TermId b) {
        return terms.Binary(BinaryOperator::kLess, a, b);
      });
  const auto rises_signed =
      each_two([](ConstraintTerms& terms, TermId a, TermId b) {
        return terms.Not(terms.Binary(BinaryOperator::kLessSigned, b, a));
      });
  const auto rises_little =
      each_two([=](ConstraintTerms& terms, TermId a, TermId b) {
        return terms.And(
            at_most(terms, a, b),
            at_most(terms, wide(terms, b), plus(terms, wide(terms, a), 16)));
      });
  const auto rises_at_most_five =
      each_two([=](ConstraintTerms& terms, TermId a, TermId b) {
        return at_most(terms, wide(terms, b), plus(terms, wide(terms, a), 5));
      });
  const auto rises_at_most_five_wrapping =
      each_two([=](ConstraintTerms& terms, TermId a, TermId b) {
        return at_most(terms, b, plus(terms, a, 5));
      });
  const auto near = each_two([=](ConstraintTerms& terms, TermId a, TermId b) {
    return terms.And(
        at_most(terms, wide(terms, b), plus(terms, wide(terms, a), 3)),
        at_most(terms, wide(terms, a), plus(terms, wide(terms, b), 3)));
  });
  const auto first_is_greatest = [=](ConstraintTerms& terms,
                                     const std::vector<TermId>& values,
                                     std::vector<TermId>& conditions) {
    for (std::size_t i = 1; i < values.size(); ++i) {
      conditions.push_back(at_most(terms, values[i], values.front()));
    }
  };
  const auto differ = [](ConstraintTerms& terms,
                         const std::vector<TermId>& values,
                         std::vector<TermId>& conditions) {
    conditions.push_back(terms.AllDifferent(values));
  };
  const auto rises_and_differs = [=](ConstraintTerms& terms,
                                     const std::vector<TermId>& values,
                                     std::vector<TermId>& conditions) {
    rises(terms, values, conditions);
    differ(terms, values, conditions);
  };
  // Each value and the two at twice its place, the least one between others.
  const auto rises_as_heap = [=](ConstraintTerms& terms,
                                 const std::vector<TermId>& values,
                                 std::vector<TermId>& conditions) {
    for (std::size_t i = 1; i < values.size(); ++i) {
      conditions.push_back(at_most(terms, values[(i - 1) / 2], values[i]));
    }
  };
  const auto rises_among_few = [=](ConstraintTerms& terms,
                                   const std::vector<TermId>& values,
                                   std::vector<TermId>& conditions) {
    rises(terms, values, conditions);
    for (const TermId value : values) {
      conditions.push_back(terms.IsAmong(
          value, ValueSet({{.low = 0, .high = 5}, {.low = 8, .high = 14}})));
    }
  };

  // Each value `low_bit` of its place makes even or odd.
  const auto of_low_bits = [](const auto& tied, const auto& low_bit) {
    return [=](ConstraintTerms& terms, const std::vector<TermId>& values,
               std::vector<TermId>& conditions) {
      tied(terms, values, conditions);
      for (std::size_t i = 0; i < values.size(); ++i) {
        conditions.push_back(terms.Equal(
            terms.Slice(values[i], 0, 1), terms.Number(low_bit(i), 1)));
      }
    };
  };
  const auto even = [](std::size_t) -> std::uint64_t { return 0; };
  const auto even_or_odd = [](std::size_t i) -> std::uint64_t { return i % 2; };

  const auto sum_of = [](ConstraintTerms& terms,
                         const std::vector<TermId>& values, bool is_signed,
                         std::uint64_t weight_step) {
    TermId sum = terms.Number(0, kSumWidth);
    for (std::size_t i = 0; i < values.size(); ++i) {
      sum = terms.Binary(
          BinaryOperator::kAdd, sum,
          terms.Binary(
              BinaryOperator::kMultiply,
              is_signed ? terms.SignExtend(values[i], kSumWidth)
                        : terms.ZeroExtend(values[i], kSumWidth),
              terms.Number(1 + (i * weight_step), kSumWidth)));
    }
    return sum;
  };
  // About a third of the greatest number for each value of few bits, and little
  // beside it for each of more.
  const auto limit_of = [](std::size_t count, std::uint32_t width) {
    return count * (width > 4 ? 100 : 5);
  };
  const Condition little = [=](ConstraintTerms& terms,
                               const std::vector<TermId>& values,
                               std::uint32_t width) {
    return at_most(
        terms, sum_of(terms, values, false, 0),
        terms.Number(limit_of(values.size(), width), kSumWidth));
  };
  // Not much more than the least that many values can differ within.
  const Condition barely = [=](ConstraintTerms& terms,
                               const std::vector<TermId>& values,
                               std::uint32_t) {
    return at_most(
        terms, sum_of(terms, values, false, 0),
        terms.Number(values.size() * ((values.size() / 2) + 4), kSumWidth));
  };
  const Condition exactly = [=](ConstraintTerms& terms,
                                const std::vector<TermId>& values,
                                std::uint32_t width) {
    return terms.Equal(
        sum_of(terms, values, false, 0),
        terms.Number(limit_of(values.size(), width), kSumWidth));
  };
  const Condition much = [=](ConstraintTerms& terms,
                             const std::vector<TermId>& values,
                             std::uint32_t width) {
    const std::uint64_t most =
        values.size() * ((std::uint64_t{1} << width) - 1);
    return at_most(
        terms, terms.Number(most - limit_of(values.size(), width), kSumWidth),
        sum_of(terms, values, false, 0));
  };
  const Condition weighed = [=](ConstraintTerms& terms,
                                const std::vector<TermId>& values,
                                std::uint32_t width) {
    return at_most(
        terms, sum_of(terms, values, false, 1),
        terms.Number(2 * limit_of(values.size(), width), kSumWidth));
  };
  const Condition about_zero = [=](ConstraintTerms& terms,
                                   const std::vector<TermId>& values,
                                   std::uint32_t) {
    const TermId moved =
        plus(terms, sum_of(terms, values, true, 0), values.size());
    return at_most(terms, moved, terms.Number(2 * values.size(), kSumWidth));
  };
  const Condition two_totals = [=](ConstraintTerms& terms,
                                   const std::vector<TermId>& values,
                                   std::uint32_t width) {
    return terms.And(
        little(terms, values, width), weighed(terms, values, width));
  };
  return {
      {"rising to little", both(rises, little)},
      {"rising to exactly", both(rises, exactly)},
      {"rising to much", both(rises, much)},
      {"rising, weighed", both(rises, weighed)},
      {"rising, of two totals", both(rises, two_totals)},
      {"rising more to little", both(rises_more, little)},
      {"rising a little to little", both(rises_little, little)},
      {"rising a little to exactly", both(rises_little, exactly)},
      {"rising, signed, about zero", both(rises_signed, about_zero)},
      {"rising among a few to little", both(rises_among_few, little)},
      {"rising at most five to little", both(rises_at_most_five, little)},
      {"rising at most five, wrapping, to little",
       both(rises_at_most_five_wrapping, little)},
      {"near to little", both(near, little)},
      {"near to exactly", both(near, exactly)},
      {"below the first to little", both(first_is_greatest, little)},
      {"rising as a heap to little", both(rises_as_heap, little)},
      {"rising and differing to barely", both(rises_and_differs, barely)},
      {"differing to barely", both(differ, barely)},
      {"differing to little", both(differ, little)},
      {"differing to exactly", both(differ, exactly)},
      {"differing to much", both(differ, much)},
      {"differing, weighed", both(differ, weighed)},
      {"rising, even and odd in turn, to little",
       both(of_low_bits(rises, even_or_odd), little)},
      {"differing evens to little", both(of_low_bits(differ, even), little)},
      {"differing, even and odd in turn, to little",
       both(of_low_bits(differ, even_or_odd), little)},
  };
}

// Every solution of values tied twice over is drawn as often as any other.
TEST(ConstraintAnswersTest, ATotalOfTiedValuesIsDrawnAlike) {
  constexpr std::uint64_t kCount = 3;
  constexpr std::uint32_t kWidth = 4;
  constexpr std::size_t kDrawsOfEach = 40;
  for (const auto& [name, tie] : TotalsOfTiedValues()) {
    SCOPED_TRACE(name);
    ConstraintTerms terms;
    const TiedValues of = tie(terms, kCount, kWidth);
    std::map<std::vector<TermValue>, Cell> times;
    for (std::uint64_t at = 0; at < std::uint64_t{1} << (kCount * kWidth);
         ++at) {
      const std::vector<std::uint64_t> held{
          at & 15U, (at >> kWidth) & 15U, at >> (2 * kWidth)};
      if (Holds(terms, of, held, kWidth)) {
        times.emplace(
            std::vector<TermValue>{{held[0]}, {held[1]}, {held[2]}},
            Cell{.expected = kDrawsOfEach});
      }
    }
    RandomizeWork work = EndlessWork(kRoomy);
    DrawRng rng{RandomSeed{31}};
    const ValuesToDraw to_draw(terms, of.conditions, of.values, work);
    for (std::size_t i = 0; i < kDrawsOfEach * times.size(); ++i) {
      const auto drawn = to_draw.Draw(rng, work);
      ASSERT_TRUE(drawn.has_value());
      EXPECT_TRUE(drawn->uniform);
      const auto found = times.find(drawn->values);
      ASSERT_NE(found, times.end());
      found->second.seen += 1;
    }
    std::vector<Cell> cells;
    for (const auto& [values, cell] : times) {
      cells.push_back(cell);
    }
    EXPECT_GT(cells.size(), 10U);
    EXPECT_LT(ChiSquaredDeviate(cells), 4.0);
  }
}

// So it is where a value that takes long strides counts so often that what one
// stride adds passes a word: a <= b with 5a + 5b + 2^31 c at most 6 * 2^64 + 4,
// c being none, one or two times 3 * 2^33, leaves both of the others zero where
// c is two.
TEST(ConstraintAnswersTest, ATotalOfLongStridesCountedOftenIsDrawnAlike) {
  constexpr std::uint32_t kNarrow = 2;
  constexpr std::uint32_t kWide = 64;
  constexpr std::uint32_t kTotal = 128;
  constexpr std::uint64_t kStride = std::uint64_t{3} << 33U;
  constexpr std::size_t kDrawsOfEach = 40;
  ConstraintTerms terms;
  const std::array values{
      terms.TermOf(terms.Leaf(kNarrow)), terms.TermOf(terms.Leaf(kNarrow)),
      terms.TermOf(terms.Leaf(kWide))};
  const auto& [a, b, c] = values;
  const auto times = [&](TermId value, std::uint64_t by) {
    return terms.Binary(
        BinaryOperator::kMultiply, terms.ZeroExtend(value, kTotal),
        terms.Number(by, kTotal));
  };
  const auto at_most = [&](TermId low, TermId high) {
    return terms.Not(terms.Binary(BinaryOperator::kLess, high, low));
  };
  const TermId total = terms.Binary(
      BinaryOperator::kAdd,
      terms.Binary(BinaryOperator::kAdd, times(a, 5), times(b, 5)),
      times(c, std::uint64_t{1} << 31U));
  constexpr std::array<std::uint64_t, 2> kMost{4, 6};
  const std::array conditions{
      terms.Or(
          terms.Equal(c, terms.Number(0, kWide)),
          terms.Or(
              terms.Equal(c, terms.Number(kStride, kWide)),
              terms.Equal(c, terms.Number(2 * kStride, kWide)))),
      at_most(a, b), at_most(total, terms.Constant(kMost, kTotal))};
  std::map<std::vector<TermValue>, Cell> times_drawn;
  for (std::uint64_t strides = 0; strides < 3; ++strides) {
    for (std::uint64_t high = 0; high < (strides == 2 ? 1U : 4U); ++high) {
      for (std::uint64_t low = 0; low <= high; ++low) {
        times_drawn.emplace(
            std::vector<TermValue>{{low}, {high}, {strides * kStride}},
            Cell{.expected = kDrawsOfEach});
      }
    }
  }
  RandomizeWork work = EndlessWork(kRoomy);
  DrawRng rng{RandomSeed{33}};
  const ValuesToDraw to_draw(terms, conditions, values, work);
  for (std::size_t i = 0; i < kDrawsOfEach * times_drawn.size(); ++i) {
    const auto drawn = to_draw.Draw(rng, work);
    ASSERT_TRUE(drawn.has_value());
    EXPECT_TRUE(drawn->uniform);
    const auto found = times_drawn.find(drawn->values);
    ASSERT_NE(found, times_drawn.end());
    found->second.seen += 1;
  }
  std::vector<Cell> cells;
  for (const auto& [drawn, cell] : times_drawn) {
    cells.push_back(cell);
  }
  EXPECT_LT(ChiSquaredDeviate(cells), 4.0);
}

// Which relations to count beside a check of the rest is found by counting some
// that are not chosen, of which the answer keeps nothing: x[i] * y[i] at most a
// thousand each, with the first of each pair in order and a total of them.
TEST(ConstraintAnswersTest, AnAnswerKeepsNoCountThatWasNotChosen) {
  constexpr std::uint64_t kCount = 32;
  constexpr std::uint32_t kWidth = 8;
  constexpr std::uint32_t kSumWidth = 16;
  constexpr std::size_t kLittle = std::size_t{1} << 21U;
  ConstraintTerms terms;
  std::vector<TermId> values;
  std::vector<TermId> conditions;
  TermId total = terms.Number(0, kSumWidth);
  const auto at_most = [&](TermId low, std::uint64_t high) {
    return terms.Not(terms.Binary(
        BinaryOperator::kLess, terms.Number(high, terms.WidthOf(low)), low));
  };
  for (std::uint64_t i = 0; i < kCount; ++i) {
    const TermId x = terms.TermOf(terms.Leaf(kWidth));
    const TermId y = terms.TermOf(terms.Leaf(kWidth));
    if (i != 0) {
      conditions.push_back(terms.Not(
          terms.Binary(BinaryOperator::kLess, x, values[values.size() - 2])));
    }
    values.insert(values.end(), {x, y});
    conditions.push_back(at_most(
        terms.Binary(
            BinaryOperator::kMultiply, terms.ZeroExtend(x, 2 * kWidth),
            terms.ZeroExtend(y, 2 * kWidth)),
        1000));
    total = terms.Binary(
        BinaryOperator::kAdd, total, terms.ZeroExtend(x, kSumWidth));
  }
  conditions.push_back(at_most(total, 100 * kCount));
  RandomizeWork work = EndlessWork(std::size_t{1} << 18U);
  const ValuesToDraw to_draw(terms, conditions, values, work);
  EXPECT_LT(to_draw.HeldBytes(), kLittle);
}

// So it is of many values, which no count of all the relations reaches.
TEST(ConstraintAnswersTest, ATotalOfManyTiedValuesIsDrawnInLittleWork) {
  constexpr std::uint64_t kCount = 32;
  constexpr std::size_t kDraws = 20;
  constexpr std::size_t kLittle = std::size_t{1} << 18U;
  const std::map<std::string, Tie> ties = TotalsOfTiedValues();
  for (const auto& [name, width] : {
           std::pair{"rising to little", 8U},
           std::pair{"rising to little", 32U},
           std::pair{"rising to exactly", 32U},
           std::pair{"rising more to little", 32U},
           std::pair{"rising a little to little", 8U},
           std::pair{"rising a little to little", 32U},
           std::pair{"rising a little to exactly", 32U},
           std::pair{"rising at most five to little", 32U},
           std::pair{"rising to much", 32U},
           std::pair{"rising, weighed", 24U},
           std::pair{"rising, signed, about zero", 8U},
           std::pair{"below the first to little", 32U},
           std::pair{"rising as a heap to little", 32U},
           std::pair{"rising and differing to barely", 32U},
           std::pair{"differing to barely", 32U},
           std::pair{"differing to little", 32U},
           std::pair{"differing to exactly", 32U},
           std::pair{"rising, even and odd in turn, to little", 8U},
           std::pair{"differing evens to little", 8U},
           std::pair{"differing evens to little", 32U},
       }) {
    SCOPED_TRACE(name + std::string{", bits "} + std::to_string(width));
    ConstraintTerms terms;
    const TiedValues of = ties.at(name)(terms, kCount, width);
    RandomizeWork work = EndlessWork(std::size_t{1} << 18U);
    DrawRng rng{RandomSeed{32}};
    const ValuesToDraw to_draw(terms, of.conditions, of.values, work);
    const std::size_t found = work.Spent();
    for (std::size_t i = 0; i < kDraws; ++i) {
      const auto drawn = to_draw.Draw(rng, work);
      ASSERT_TRUE(drawn.has_value());
      EXPECT_TRUE(drawn->uniform);
      std::vector<std::uint64_t> held;
      for (const TermValue& value : drawn->values) {
        held.push_back(value.front());
      }
      EXPECT_TRUE(Holds(terms, of, held, width));
    }
    EXPECT_LT((work.Spent() - found) / kDraws, kLittle);
  }
}

// What drawing under a total takes follows how many values it adds, each its
// own number of times, and not how far it reaches.
TEST(ConstraintAnswersTest, ATotalCostsItsValuesHoweverFarItReaches) {
  constexpr std::uint32_t kWidth = 32;
  constexpr std::uint32_t kSumWidth = 48;
  constexpr std::size_t kDraws = 20;
  constexpr std::size_t kLittleToFind = std::size_t{1} << 18U;
  constexpr std::size_t kLittleToDraw = std::size_t{1} << 13U;
  enum class Asks : std::uint8_t { kAtMost, kExactly, kBetween, kRising };
  for (const std::uint64_t count : {8U, 32U}) {
    for (const std::uint64_t limit :
         {3'200ULL, 12'800ULL, 100'000ULL, 800'000ULL, 4'000'000'000ULL}) {
      for (const Asks asks :
           {Asks::kAtMost, Asks::kExactly, Asks::kBetween, Asks::kRising}) {
        SCOPED_TRACE(
            std::to_string(count) + " values to " + std::to_string(limit) +
            ", asked " + std::to_string(static_cast<int>(asks)));
        ConstraintTerms terms;
        TiedValues of;
        TermId total = terms.Number(0, kSumWidth);
        for (std::uint64_t i = 0; i < count; ++i) {
          const TermId value = terms.TermOf(terms.Leaf(kWidth));
          const std::uint64_t times = asks == Asks::kRising ? 1 : count - i;
          total = terms.Binary(
              BinaryOperator::kAdd, total,
              terms.Binary(
                  BinaryOperator::kMultiply, terms.ZeroExtend(value, kSumWidth),
                  terms.Number(times, kSumWidth)));
          if (asks == Asks::kRising && i != 0) {
            of.conditions.push_back(terms.Not(
                terms.Binary(BinaryOperator::kLess, value, of.values.back())));
          }
          of.values.push_back(value);
        }
        const TermId most = terms.Number(limit, kSumWidth);
        if (asks == Asks::kExactly) {
          of.conditions.push_back(terms.Equal(total, most));
        } else {
          of.conditions.push_back(
              terms.Not(terms.Binary(BinaryOperator::kLess, most, total)));
        }
        if (asks == Asks::kBetween) {
          of.conditions.push_back(terms.Not(terms.Binary(
              BinaryOperator::kLess, total,
              terms.Number(limit - (limit / 1000), kSumWidth))));
        }
        RandomizeWork work = EndlessWork(std::size_t{1} << 14U);
        DrawRng rng{RandomSeed{34}};
        const ValuesToDraw to_draw(terms, of.conditions, of.values, work);
        const std::size_t found = work.Spent();
        EXPECT_LT(found, kLittleToFind);
        for (std::size_t i = 0; i < kDraws; ++i) {
          const auto drawn = to_draw.Draw(rng, work);
          ASSERT_TRUE(drawn.has_value());
          EXPECT_TRUE(drawn->uniform);
          std::vector<std::uint64_t> held;
          for (const TermValue& value : drawn->values) {
            held.push_back(value.front());
          }
          EXPECT_TRUE(Holds(terms, of, held, kWidth));
        }
        EXPECT_LT((work.Spent() - found) / kDraws, kLittleToDraw);
      }
    }
  }
}

// What is asked of some values beside a limit on what they add up to, each
// counted a number of times of its own.
struct TotalBesides {
  bool in_order = false;
  bool has_kind = false;
  // Where no value may be, ranges apart; none where the least is zero.
  std::uint64_t gap_from = 0;
  std::uint64_t gap_to = 0;
  // The most each value may be.
  std::uint64_t most = 0;
  // Whether a second total holds of the same values, each its own times.
  bool has_two_totals = false;
  // Whether the total is to be near the most it can be and not near zero.
  bool from_the_top = false;
};

// Values under a total that something else ties or limits as well are drawn in
// work that follows how many they are, and not how far their total reaches nor
// how far apart their ranges lie.
TEST(ConstraintAnswersTest, SeveralLimitsOfTheSameValuesAreMetInLittleWork) {
  constexpr std::uint32_t kWidth = 32;
  constexpr std::uint32_t kSumWidth = 48;
  constexpr std::size_t kDraws = 20;
  constexpr std::size_t kLittleToFind = std::size_t{1} << 21U;
  constexpr std::size_t kLittleToDraw = std::size_t{1} << 16U;
  constexpr std::uint64_t kAny = 0xFFFFFFFF;
  const std::map<std::string, TotalBesides> forms{
      {"an order and a kind",
       {.in_order = true, .has_kind = true, .most = kAny}},
      {"ranges apart",
       {.gap_from = 100'001, .gap_to = 2'999'999, .most = 4'000'000}},
      {"ranges further apart",
       {.gap_from = 100'001, .gap_to = 2'999'999'999, .most = 4'000'000'000}},
      {"ranges apart and an order",
       {.in_order = true,
        .gap_from = 100'001,
        .gap_to = 2'999'999,
        .most = 4'000'000}},
      {"an order and a most", {.in_order = true, .most = 4'000'000}},
      {"an order and two totals",
       {.in_order = true, .most = 4'000'000, .has_two_totals = true}},
      {"an order and a least total",
       {.in_order = true, .most = 4'000'000, .from_the_top = true}},
      {"a kind and a least total",
       {.has_kind = true, .most = 4'000'000, .from_the_top = true}},
  };
  for (const std::uint64_t count : {8U, 32U}) {
    for (const std::uint64_t each : {200ULL, 12'500'000ULL}) {
      for (const auto& [name, form] : forms) {
        const std::uint64_t limit = each * count;
        SCOPED_TRACE(
            name + ", " + std::to_string(count) + " values, " +
            std::to_string(limit));
        ConstraintTerms terms;
        TiedValues of;
        const auto number = [&](std::uint64_t value) {
          return terms.Number(value, kWidth);
        };
        const auto at_most = [&](TermId low, TermId high) {
          return terms.Not(terms.Binary(BinaryOperator::kLess, high, low));
        };
        const auto times = [&](TermId value, std::uint64_t by) {
          return terms.Binary(
              BinaryOperator::kMultiply, terms.ZeroExtend(value, kSumWidth),
              terms.Number(by, kSumWidth));
        };
        TermId total = terms.Number(0, kSumWidth);
        TermId second = total;
        std::uint64_t reach = 0;
        std::optional<TermId> before;
        for (std::uint64_t i = 0; i < count; ++i) {
          const TermId value = terms.TermOf(terms.Leaf(kWidth));
          of.values.push_back(value);
          of.conditions.push_back(at_most(value, number(form.most)));
          if (form.gap_from != 0) {
            of.conditions.push_back(terms.Or(
                terms.Binary(
                    BinaryOperator::kLess, value, number(form.gap_from)),
                terms.Binary(
                    BinaryOperator::kLess, number(form.gap_to), value)));
          }
          if (form.has_kind) {
            const TermId kind = terms.TermOf(terms.Leaf(kWidth));
            of.values.push_back(kind);
            of.conditions.push_back(at_most(kind, number(1)));
            of.conditions.push_back(terms.Or(
                terms.Equal(kind, number(0)), at_most(value, number(50))));
          }
          if (form.in_order && before.has_value()) {
            of.conditions.push_back(at_most(*before, value));
          }
          before = value;
          total = terms.Binary(
              BinaryOperator::kAdd, total, times(value, count - i));
          second = terms.Binary(
              BinaryOperator::kAdd, second, times(value, 1 + (i * 7 % 5)));
          reach += form.most * (count - i);
        }
        of.conditions.push_back(
            form.from_the_top
                ? at_most(
                      terms.Number(reach - std::min(reach, limit), kSumWidth),
                      total)
                : at_most(total, terms.Number(limit, kSumWidth)));
        if (form.has_two_totals) {
          of.conditions.push_back(
              at_most(second, terms.Number(limit / 6, kSumWidth)));
        }
        RandomizeWork work = EndlessWork(std::size_t{1} << 14U);
        DrawRng rng{RandomSeed{35}};
        const ValuesToDraw to_draw(terms, of.conditions, of.values, work);
        const std::size_t found = work.Spent();
        EXPECT_LT(found, kLittleToFind);
        for (std::size_t i = 0; i < kDraws; ++i) {
          const auto drawn = to_draw.Draw(rng, work);
          ASSERT_TRUE(drawn.has_value());
          EXPECT_TRUE(drawn->uniform);
          std::vector<std::uint64_t> held;
          for (const TermValue& value : drawn->values) {
            held.push_back(value.front());
          }
          EXPECT_TRUE(Holds(terms, of, held, kWidth));
        }
        EXPECT_LT((work.Spent() - found) / kDraws, kLittleToDraw);
      }
    }
  }
}

// Two totals over values whose ranges put them nearly in order are met by
// drawing for the totals, and by counting the order with few draws lost to the
// totals, which is many times less work a draw. Having the first way does not
// keep the second from being found.
TEST(ConstraintAnswersTest, ACheaperWayToDrawIsFoundPastOneThatAnswers) {
  constexpr std::uint32_t kWidth = 32;
  constexpr std::uint32_t kSumWidth = 48;
  constexpr std::uint64_t kCount = 25;
  constexpr std::size_t kDraws = 20;
  constexpr std::size_t kLittleToDraw = 1024;
  ConstraintTerms terms;
  TiedValues of;
  const auto at_most = [&](TermId low, TermId high) {
    return terms.Not(terms.Binary(BinaryOperator::kLess, high, low));
  };
  TermId total = terms.Number(0, kSumWidth);
  TermId second = total;
  for (std::uint64_t i = 0; i < kCount; ++i) {
    const TermId value = terms.TermOf(terms.Leaf(kWidth));
    of.conditions.push_back(at_most(terms.Number(1000 * i, kWidth), value));
    of.conditions.push_back(
        at_most(value, terms.Number((1000 * i) + 1200, kWidth)));
    if (i != 0) {
      of.conditions.push_back(at_most(of.values.back(), value));
    }
    of.values.push_back(value);
    const TermId wide = terms.ZeroExtend(value, kSumWidth);
    total = terms.Binary(BinaryOperator::kAdd, total, wide);
    second = terms.Binary(
        BinaryOperator::kAdd, second,
        terms.Binary(
            BinaryOperator::kMultiply, wide,
            terms.Number(1 + (i % 3), kSumWidth)));
  }
  of.conditions.push_back(at_most(total, terms.Number(307'500, kSumWidth)));
  of.conditions.push_back(at_most(second, terms.Number(604'250, kSumWidth)));
  RandomizeWork work = EndlessWork(std::size_t{1} << 18U);
  DrawRng rng{RandomSeed{36}};
  const ValuesToDraw to_draw(terms, of.conditions, of.values, work);
  const std::size_t found = work.Spent();
  for (std::size_t i = 0; i < kDraws; ++i) {
    const auto drawn = to_draw.Draw(rng, work);
    ASSERT_TRUE(drawn.has_value());
    EXPECT_TRUE(drawn->uniform);
    std::vector<std::uint64_t> held;
    for (const TermValue& value : drawn->values) {
      held.push_back(value.front());
    }
    EXPECT_TRUE(Holds(terms, of, held, kWidth));
  }
  EXPECT_LT((work.Spent() - found) / kDraws, kLittleToDraw);
}

// Conditions on some bits of a value leave it one value beside the others it is
// compared with: evens and any number that all differ are a choice of evens and
// one of what those leave, and evens between any numbers in order are counted
// by the ways past each.
TEST(ConstraintAnswersTest, ValuesSomeBitsOfWhichAreToldAreComparedWhole) {
  constexpr std::uint64_t kCount = 32;
  constexpr std::uint32_t kWidth = 8;
  constexpr std::size_t kLittle = std::size_t{1} << 14U;
  const auto evens_among = [](ConstraintTerms& terms) {
    TiedValues of;
    for (std::uint64_t i = 0; i < kCount; ++i) {
      of.values.push_back(terms.TermOf(terms.Leaf(kWidth)));
      if (i % 2 == 0) {
        of.conditions.push_back(terms.Equal(
            terms.Slice(of.values.back(), 0, 1), terms.Number(0, 1)));
      }
    }
    return of;
  };
  const auto below = [](ConstraintTerms& terms, TermId a, TermId b) {
    return terms.Binary(BinaryOperator::kLess, a, b);
  };
  {
    constexpr std::uint64_t kNumbers = kCount + 2;
    ConstraintTerms terms;
    TiedValues of = evens_among(terms);
    for (std::uint64_t i = 0; i < kCount; ++i) {
      of.conditions.push_back(
          below(terms, of.values[i], terms.Number(kNumbers, kWidth)));
      for (std::uint64_t j = 0; j < i; ++j) {
        of.conditions.push_back(
            terms.Not(terms.Equal(of.values[i], of.values[j])));
      }
    }
    Natural expected{1};
    for (std::uint64_t i = 0; i < kCount / 2; ++i) {
      expected = expected * Natural{(kNumbers / 2) - i} *
                 Natural{kNumbers - (kCount / 2) - i};
    }
    RandomizeWork work = EndlessWork(kLittle);
    EXPECT_EQ(CountValues(terms, of.conditions, of.values, work), expected);
  }
  ConstraintTerms terms;
  TiedValues of = evens_among(terms);
  for (std::uint64_t i = 1; i < kCount; ++i) {
    of.conditions.push_back(below(terms, of.values[i - 1], of.values[i]));
  }
  // The ways to go on from each number, the last value first.
  std::vector<Natural> ways(std::size_t{1} << kWidth, Natural{1});
  Natural expected;
  for (std::uint64_t i = kCount; i-- > 0;) {
    Natural sum;
    for (std::size_t number = ways.size(); number-- > 0;) {
      const Natural past = sum;
      if (i % 2 != 0 || number % 2 == 0) {
        sum = sum + ways[number];
      }
      ways[number] = past;
    }
    expected = sum;
  }
  RandomizeWork work = EndlessWork(kLittle);
  EXPECT_EQ(CountValues(terms, of.conditions, of.values, work), expected);
}

// Of values that are each a number of a long list, only the sums they come to
// are looked at, however wide the numbers are and however often a sum wraps.
TEST(ConstraintAnswersTest, ASumOfListedNumbersIsCountedInLittleWork) {
  constexpr std::size_t kListed = 1000;
  constexpr std::uint32_t kWidth = 32;
  constexpr std::uint64_t kHeld = std::uint64_t{1} << kWidth;
  constexpr std::size_t kLittle = std::size_t{1} << 14U;
  std::mt19937_64 numbers(1);
  std::set<std::uint64_t> listed;
  while (listed.size() < kListed) {
    listed.insert(numbers() % kHeld);
  }
  std::vector<lyra::runtime::ValueRange> ranges;
  for (const std::uint64_t number : listed) {
    AddNumber(ranges, number);
  }
  const std::uint64_t sum = (*listed.begin() + *listed.rbegin() +
                             *std::next(listed.begin(), kListed / 2)) %
                            kHeld;

  ConstraintTerms terms;
  TiedValues of;
  TermId added = terms.Number(0, kWidth);
  for (int i = 0; i < 3; ++i) {
    of.values.push_back(terms.TermOf(terms.Leaf(kWidth)));
    of.conditions.push_back(terms.IsAmong(of.values.back(), ValueSet(ranges)));
    added = terms.Binary(BinaryOperator::kAdd, added, of.values.back());
  }
  of.conditions.push_back(terms.Equal(added, terms.Number(sum, kWidth)));

  std::uint64_t expected = 0;
  for (const std::uint64_t a : listed) {
    for (const std::uint64_t b : listed) {
      expected += listed.count((sum - a - b) % kHeld);
    }
  }
  RandomizeWork work = EndlessWork(kLittle);
  EXPECT_EQ(
      CountValues(terms, of.conditions, of.values, work), Natural{expected});
}

// Of entries whose sizes come to a limit, each size is as likely as the ways
// the value it bounds and the other entries have beside it, all of them equally
// likely: both where every size leaves that value about as many numbers and
// where the sizes seldom drawn leave it by far the most.
TEST(ConstraintAnswersTest, ASizeInATotalIsDrawnByWhatItLeavesTheRest) {
  constexpr std::size_t kEntries = 32;
  constexpr std::size_t kLimit = 10 * kEntries;
  constexpr std::uint32_t kWidth = 8;
  constexpr std::uint32_t kSumWidth = 16;
  constexpr std::size_t kNumbers = std::size_t{1} << kWidth;
  constexpr std::size_t kDraws = 4000;
  constexpr double kLeastDue = 10;
  struct Bounded {
    std::string name;
    // How many numbers the value may be beside a size.
    std::function<std::size_t(std::size_t)> beside;
    std::function<TermId(ConstraintTerms&, TermId, TermId)> stated;
  };
  const auto below = [&](ConstraintTerms& terms, TermId a, std::uint64_t b) {
    return terms.Binary(BinaryOperator::kLess, a, terms.Number(b, kWidth));
  };
  const std::vector<Bounded> forms{
      {.name = "four beside a small size and one beside any other",
       .beside = [](std::size_t size) { return size < 10 ? 4 : 1; },
       .stated =
           [&](ConstraintTerms& terms, TermId size, TermId value) {
             return terms.And(
                 below(terms, value, 4),
                 terms.Or(below(terms, value, 1), below(terms, size, 10)));
           }},
      {.name = "up to twice the size and one",
       .beside =
           [&](std::size_t size) { return std::min((2 * size) + 2, kNumbers); },
       .stated =
           [&](ConstraintTerms& terms, TermId size, TermId value) {
             return terms.Not(terms.Binary(
                 BinaryOperator::kLess, size,
                 terms.Binary(
                     BinaryOperator::kShiftRight, value,
                     terms.Number(1, kWidth))));
           }}};
  for (const Bounded& form : forms) {
    SCOPED_TRACE(form.name);
    ConstraintTerms terms;
    std::vector<TermId> values;
    std::vector<TermId> conditions;
    TermId sum = terms.Number(0, kSumWidth);
    for (std::size_t entry = 0; entry < kEntries; ++entry) {
      const TermId size = terms.TermOf(terms.Leaf(kWidth));
      const TermId value = terms.TermOf(terms.Leaf(kWidth));
      values.insert(values.end(), {size, value});
      conditions.push_back(form.stated(terms, size, value));
      sum = terms.Binary(
          BinaryOperator::kAdd, sum, terms.ZeroExtend(size, kSumWidth));
    }
    conditions.push_back(terms.Not(terms.Binary(
        BinaryOperator::kLess, terms.Number(kLimit, kSumWidth), sum)));

    const auto beside = [&](std::size_t size) {
      return static_cast<double>(form.beside(size));
    };
    // The ways of the other entries, by what their sizes come to at most.
    std::vector<double> others(kLimit + 1, 1);
    for (std::size_t entry = 1; entry < kEntries; ++entry) {
      std::vector<double> with(kLimit + 1, 0);
      for (std::size_t limit = 0; limit <= kLimit; ++limit) {
        for (std::size_t size = 0; size < std::min(kNumbers, limit + 1);
             ++size) {
          with[limit] += beside(size) * others[limit - size];
        }
      }
      others = std::move(with);
    }
    double all = 0;
    for (std::size_t size = 0; size < kNumbers; ++size) {
      all += beside(size) * others[kLimit - size];
    }

    RandomizeWork work = EndlessWork(kRoomy);
    DrawRng rng{RandomSeed{27}};
    const ValuesToDraw to_draw(terms, conditions, values, work);
    const std::array entries{std::size_t{0}, kEntries / 2, kEntries - 1};
    std::array<std::array<std::size_t, kNumbers>, entries.size()> seen{};
    for (std::size_t draw = 0; draw < kDraws; ++draw) {
      const auto drawn = to_draw.Draw(rng, work);
      ASSERT_TRUE(drawn.has_value());
      ASSERT_TRUE(drawn->uniform);
      for (std::size_t i = 0; i < entries.size(); ++i) {
        ++seen.at(i).at(drawn->values[2 * entries.at(i)].front());
      }
    }
    for (std::size_t i = 0; i < entries.size(); ++i) {
      // The numbers due seldom, the greatest ones, are taken together.
      std::vector<Cell> cells;
      Cell seldom;
      for (std::size_t size = 0; size < kNumbers; ++size) {
        const Cell cell{
            .expected = kDraws * beside(size) * others[kLimit - size] / all,
            .seen = static_cast<double>(seen.at(i).at(size))};
        if (cell.expected >= kLeastDue) {
          cells.push_back(cell);
        } else {
          seldom.expected += cell.expected;
          seldom.seen += cell.seen;
        }
      }
      cells.push_back(seldom);
      EXPECT_LT(ChiSquaredDeviate(cells), 4.0) << "entry " << entries.at(i);
    }
  }
}

// A value the others decide, as an address is by a row, a place in it and what
// is taken off, leaves them as free as they were, however long a row is.
TEST(ConstraintAnswersTest, AnAddressIsCountedAsWhatItIsMadeOf) {
  constexpr std::uint32_t kWidth = 32;
  constexpr std::size_t kFewVisits = 1500;
  constexpr std::uint64_t kRows = 2000;
  for (const std::uint64_t row_length : {3U, 64U, 4096U}) {
    for (const bool address_first : {true, false}) {
      SCOPED_TRACE(std::format("rows of {}, {}", row_length, address_first));
      ConstraintTerms terms;
      const auto value = [&](std::uint32_t width) {
        return terms.TermOf(terms.Leaf(width));
      };
      TiedValues of;
      const TermId first = value(address_first ? kWidth : 11);
      const TermId second = value(address_first ? 11 : kWidth);
      const TermId address = address_first ? first : second;
      const TermId row = address_first ? second : first;
      const TermId place = value(6);
      const TermId taken_off = value(2);
      of.values = {address, row, place, taken_off};
      const auto extended = [&](TermId term) {
        return terms.ZeroExtend(term, kWidth);
      };
      const TermId start = terms.Binary(
          BinaryOperator::kAdd, terms.Number(0x40000000, kWidth),
          terms.Binary(
              BinaryOperator::kMultiply, extended(row),
              terms.Number(row_length, kWidth)));
      of.conditions = {
          terms.Binary(BinaryOperator::kLess, row, terms.Number(kRows, 11)),
          terms.Equal(
              address,
              terms.Binary(
                  BinaryOperator::kSubtract,
                  terms.Binary(BinaryOperator::kAdd, start, extended(place)),
                  extended(taken_off)))};
      RandomizeWork work = EndlessWork(kRoomy);
      EXPECT_EQ(
          CountValues(terms, of.conditions, of.values, work),
          Natural{kRows * 64 * 4});
      EXPECT_LT(work.Spent(), kFewVisits);
      DrawRng rng{RandomSeed{25}};
      for (int i = 0; i < 20; ++i) {
        const auto drawn =
            DrawUniformly(terms, of.conditions, of.values, work, rng);
        ASSERT_TRUE(drawn.has_value());
        const auto held = [&](std::size_t at) { return drawn->at(at).front(); };
        EXPECT_LT(held(1), kRows);
        EXPECT_EQ(
            held(0), 0x40000000 + (held(1) * row_length) + held(2) - held(3));
      }
    }
  }
}

// What it takes to count values tied by a tree of relations follows how many
// they are and not how many numbers each may be.
TEST(ConstraintAnswersTest, ATreeOfWideValuesIsCountedInLittleWork) {
  constexpr std::size_t kLittle = std::size_t{1} << 14U;
  constexpr std::uint64_t kCount = 32;
  for (const auto& [name, tie] : Ties()) {
    for (const std::uint32_t width : {8U, 16U, 64U}) {
      SCOPED_TRACE(name + ", width " + std::to_string(width));
      ConstraintTerms terms;
      const TiedValues of = tie(terms, kCount, width);
      RandomizeWork work = EndlessWork(kLittle);
      const auto count = CountValues(terms, of.conditions, of.values, work);
      if (!count.has_value()) {
        ADD_FAILURE() << "not counted";
        continue;
      }
      const Natural numbers = Natural{1}.ShiftedLeft(width);
      const Natural most{40 * kCount};
      // What some ties leave is as many ways as to take `taken` things of `of`.
      struct Taken {
        Natural of;
        std::uint64_t taken;
      };
      std::map<std::string, Taken> known{
          {"in order", {.of = numbers, .taken = kCount}},
          {"in order or equal",
           {.of = numbers + Natural{kCount - 1}, .taken = kCount}}};
      if (most < numbers) {
        known.insert(
            {{"at most a total",
              {.of = most + Natural{kCount}, .taken = kCount}},
             {"a total",
              {.of = most + Natural{kCount - 1}, .taken = kCount - 1}}});
      }
      if (const auto found = known.find(name); found != known.end()) {
        Natural expected{1};
        Natural orders{1};
        for (std::uint64_t i = 0; i < found->second.taken; ++i) {
          expected = expected * (found->second.of - Natural{i});
          orders = orders * Natural{i + 1};
        }
        EXPECT_EQ(*count * orders, expected);
      }
      DrawRng rng{RandomSeed{22}};
      for (int i = 0; i < 5; ++i) {
        const auto drawn =
            DrawUniformly(terms, of.conditions, of.values, work, rng);
        ASSERT_TRUE(drawn.has_value());
        std::vector<std::uint64_t> held;
        for (const TermValue& value : *drawn) {
          held.push_back(value.front());
        }
        EXPECT_TRUE(Holds(terms, of, held, width));
      }
    }
  }
}

// Values that all differ are counted over the numbers they may be, so many of
// them cost no more than few do, and what ties one of them to another value
// costs what it would alone.
TEST(ConstraintAnswersTest, ManyUnlikeValuesAreCountedInLittleWork) {
  constexpr std::size_t kLittle = std::size_t{1} << 14U;
  struct Asked {
    std::string name;
    std::uint64_t count = 0;
    std::uint32_t width = 0;
    // As many ways as to take each value in turn out of all the numbers.
    bool in_turn = false;
  };
  const std::vector<Asked> problems{
      {.name = "all unlike", .count = 32, .width = 8, .in_turn = true},
      {.name = "all unlike", .count = 200, .width = 8, .in_turn = true},
      {.name = "all unlike", .count = 256, .width = 8, .in_turn = true},
      {.name = "all unlike", .count = 200, .width = 64, .in_turn = true},
      {.name = "each two unlike", .count = 64, .width = 8, .in_turn = true},
      {.name = "all unlike in order or equal", .count = 200, .width = 8},
      {.name = "all unlike in signed order or equal", .count = 32, .width = 32},
      {.name = "all unlike in falling order or equal",
       .count = 32,
       .width = 32},
      {.name = "all unlike in order in either half", .count = 32, .width = 32},
      {.name = "unlike and at most others", .count = 32, .width = 8},
      {.name = "unlike and at most others as signed", .count = 32, .width = 8},
      {.name = "unlike and small where others are not",
       .count = 64,
       .width = 32}};
  const std::map<std::string, Tie> ties = TiesOfUnlike();
  for (const Asked& asked : problems) {
    SCOPED_TRACE(
        std::format("{}, {} of {} bits", asked.name, asked.count, asked.width));
    ConstraintTerms terms;
    const TiedValues of = ties.at(asked.name)(terms, asked.count, asked.width);
    RandomizeWork work = EndlessWork(kLittle);
    const auto count = CountValues(terms, of.conditions, of.values, work);
    if (!count.has_value()) {
      ADD_FAILURE() << "not counted";
      continue;
    }
    if (asked.in_turn) {
      Natural expected{1};
      for (std::uint64_t i = 0; i < asked.count; ++i) {
        expected =
            expected * (Natural{1}.ShiftedLeft(asked.width) - Natural{i});
      }
      EXPECT_EQ(*count, expected);
    }
    DrawRng rng{RandomSeed{22}};
    for (int i = 0; i < 5; ++i) {
      const auto drawn =
          DrawUniformly(terms, of.conditions, of.values, work, rng);
      ASSERT_TRUE(drawn.has_value());
      std::vector<std::uint64_t> held;
      for (const TermValue& value : *drawn) {
        held.push_back(value.front());
      }
      EXPECT_TRUE(Holds(terms, of, held, asked.width));
    }
  }
}

// A product with a limit leaves the other factor the same numbers over whole
// ranges of one, so what ties many such pairs costs a step for each range and
// not one for each number.
TEST(ConstraintAnswersTest, ManyProductsAreCountedInLittleWork) {
  constexpr std::size_t kLittle = std::size_t{1} << 14U;
  struct Size {
    std::uint64_t count = 0;
    std::uint32_t width = 0;
    std::size_t nodes = 0;
  };
  const std::vector<Size> any{
      {.count = 32, .width = 8, .nodes = kLittle},
      {.count = 64, .width = 8, .nodes = kLittle},
      {.count = 32, .width = 32, .nodes = kLittle}};
  // A product that wraps is one of as many ranges as it may wrap times.
  const std::vector<Size> of_few_bits{
      {.count = 32, .width = 8, .nodes = kRoomy}};
  std::map<std::string, Tie> ties = TiesOfProducts();
  // No tree reads one value two ways.
  ties.erase("products of signed factors in unsigned order");
  for (const auto& [name, tie] : ties) {
    for (const auto& [count, width, nodes] :
         name.contains("wrap") ? of_few_bits : any) {
      SCOPED_TRACE(std::format("{}, {} of {} bits", name, count, width));
      ConstraintTerms terms;
      const TiedValues of = tie(terms, count, width);
      RandomizeWork work = EndlessWork(nodes);
      const auto ways = CountValues(terms, of.conditions, of.values, work);
      if (!ways.has_value()) {
        ADD_FAILURE() << "not counted";
        continue;
      }
      DrawRng rng{RandomSeed{26}};
      for (int i = 0; i < 5; ++i) {
        const auto drawn =
            DrawUniformly(terms, of.conditions, of.values, work, rng);
        ASSERT_TRUE(drawn.has_value());
        std::vector<std::uint64_t> held;
        for (const TermValue& value : *drawn) {
          held.push_back(value.front());
        }
        EXPECT_TRUE(Holds(terms, of, held, width));
      }
    }
  }
}

// Values asked for beside others that need only exist: where one choice of
// those fits every number the asked ones may be, the count is of the asked ones
// alone, and what it takes grows as they do.
TEST(ConstraintAnswersTest, ValuesOneChoiceFitsAreCountedWithoutThem) {
  constexpr std::size_t kLittle = std::size_t{1} << 14U;
  constexpr std::uint32_t kSumWidth = 80;
  const auto at_most = [](ConstraintTerms& terms, TermId a, TermId b) {
    return terms.Not(terms.Binary(BinaryOperator::kLess, b, a));
  };
  struct Entry {
    TermId asked;
    TermId other;
  };
  struct Entries {
    // How many numbers each asked value then has.
    std::uint64_t numbers = 0;
    std::function<TermId(ConstraintTerms&, const Entry&)> in_each;
    std::function<TermId(ConstraintTerms&, TermId, TermId)> in_turn;
  };
  // The other is no less than half of the asked one, and the two come to no
  // more than three hundred, so that the asked one is no more than two hundred.
  const auto between = [=](ConstraintTerms& terms, const Entry& entry) {
    const std::uint32_t width = terms.WidthOf(entry.asked);
    return terms.And(
        at_most(
            terms,
            terms.Binary(
                BinaryOperator::kAdd, terms.ZeroExtend(entry.asked, kSumWidth),
                terms.ZeroExtend(entry.other, kSumWidth)),
            terms.Number(300, kSumWidth)),
        at_most(
            terms,
            terms.Binary(
                BinaryOperator::kShiftRight, entry.asked,
                terms.Number(1, width)),
            entry.other));
  };
  // The asked one, any of four, names what the other is one of.
  const auto of_a_named_set = [](ConstraintTerms& terms, const Entry& entry) {
    TermId all =
        terms.IsAmong(entry.asked, ValueSet::Of({.low = 0, .high = 3}));
    const std::array sets{
        ValueSet::Of({.low = 1, .high = 140}),
        ValueSet::Of({.low = 20, .high = 200}),
        ValueSet::Of({.low = 0, .high = 99})};
    for (std::size_t i = 0; i < sets.size(); ++i) {
      all = terms.And(
          all,
          terms.Or(
              terms.Not(terms.Equal(
                  entry.asked, terms.Number(i, terms.WidthOf(entry.asked)))),
              terms.IsAmong(entry.other, sets.at(i))));
    }
    return all;
  };
  const auto unlike = [](ConstraintTerms& terms, TermId a, TermId b) {
    return terms.Not(terms.Equal(a, b));
  };
  const std::map<std::string, Entries> forms{
      {"in order", {.numbers = 201, .in_each = between, .in_turn = at_most}},
      {"in order of a set another names",
       {.numbers = 4, .in_each = of_a_named_set, .in_turn = at_most}},
      {"unlike of a set another names",
       {.numbers = 4, .in_each = of_a_named_set, .in_turn = unlike}}};
  for (const auto& [name, form] : forms) {
    for (const std::uint32_t width : {8U, 32U}) {
      std::map<std::size_t, std::size_t> spent;
      for (const std::size_t count : {0U, 1U, 4U, 16U, 32U, 256U}) {
        SCOPED_TRACE(
            name + ", " + std::to_string(count) + " of width " +
            std::to_string(width));
        ConstraintTerms terms;
        std::vector<Entry> entries;
        std::vector<TermId> asked;
        std::vector<TermId> conditions;
        Natural expected{1};
        for (std::size_t i = 0; i < count; ++i) {
          entries.push_back(
              {.asked = terms.TermOf(terms.Leaf(width)),
               .other = terms.TermOf(terms.Leaf(width))});
          asked.push_back(entries.back().asked);
          conditions.push_back(form.in_each(terms, entries.back()));
          if (i > 0) {
            conditions.push_back(
                form.in_turn(terms, entries[i - 1].other, entries[i].other));
          }
          expected = expected * Natural{form.numbers};
        }
        RandomizeWork work = EndlessWork(count > 32 ? kRoomy : kLittle);
        EXPECT_EQ(CountValues(terms, conditions, asked, work), expected);
        spent.emplace(count, work.Spent());
        DrawRng rng{RandomSeed{26}};
        ValuesToDraw to_draw(terms, conditions, asked, work);
        const std::size_t found = work.Spent();
        const auto drawn = to_draw.Draw(rng, work);
        ASSERT_TRUE(drawn.has_value());
        EXPECT_TRUE(drawn->uniform);
        EXPECT_LE(work.Spent() - found, 64 * count);
      }
      EXPECT_LT(spent.at(32), 3 * spent.at(16)) << name;
      EXPECT_LT(spent.at(256), 16 * spent.at(32)) << name;
    }
  }
}

// The numbers a value may be for its quotient by a constant to be some number,
// or on one side of it, are those the host's own arithmetic finds, and take
// less work than trying each does.
TEST(ConstraintAnswersTest, AConditionOnAQuotientIsReadOffItsText) {
  constexpr std::uint32_t kWidth = 8;
  constexpr std::uint64_t kNumbers = 256;
  const auto as_signed = [](std::uint64_t x) {
    return static_cast<std::int8_t>(x);
  };
  struct Quotient {
    BinaryOperator op;
    std::vector<std::uint64_t> by;
    std::function<std::uint64_t(std::uint64_t, std::uint64_t)> of;
  };
  const std::vector<std::uint64_t> places{1, 3, 7};
  const std::vector<Quotient> quotients{
      {.op = BinaryOperator::kShiftRight,
       .by = places,
       .of = [](std::uint64_t x, std::uint64_t by) { return x >> by; }},
      {.op = BinaryOperator::kShiftRightSigned,
       .by = places,
       .of =
           [&](std::uint64_t x, std::uint64_t by) {
             return static_cast<std::uint8_t>(as_signed(x) >> by);
           }},
      {.op = BinaryOperator::kDivide,
       .by = {3, 10, 200},
       .of = std::divides<>()}};
  struct Comparison {
    BinaryOperator op;
    std::function<bool(std::uint64_t, std::uint64_t)> holds;
  };
  const std::vector<Comparison> comparisons{
      {.op = BinaryOperator::kEqual, .holds = std::equal_to<>()},
      {.op = BinaryOperator::kLess, .holds = std::less<>()},
      {.op = BinaryOperator::kLessSigned,
       .holds = [&](std::uint64_t a, std::uint64_t b) {
         return as_signed(a) < as_signed(b);
       }}};
  for (const Quotient& quotient : quotients) {
    for (const std::uint64_t by : quotient.by) {
      for (const Comparison& comparison : comparisons) {
        for (const std::uint64_t number : {0, 1, 5, 31, 127, 128, 250, 255}) {
          SCOPED_TRACE(
              std::format(
                  "operator {} by {}, comparison {} with {}",
                  static_cast<int>(quotient.op), by,
                  static_cast<int>(comparison.op), number));
          std::vector<lyra::runtime::ValueRange> found;
          for (std::uint64_t x = 0; x < kNumbers; ++x) {
            if (comparison.holds(quotient.of(x, by), number)) {
              found.push_back({.low = x, .high = x});
            }
          }
          const Natural expected{found.size()};
          ConstraintTerms terms;
          const TermId x = terms.TermOf(terms.Leaf(kWidth));
          const TermId holds = terms.Binary(
              comparison.op,
              terms.Binary(quotient.op, x, terms.Number(by, kWidth)),
              terms.Number(number, kWidth));
          RandomizeWork work = EndlessWork(kRoomy);
          EXPECT_EQ(
              CountValues(terms, std::array{holds}, std::array{x}, work),
              expected);
          EXPECT_LT(work.Spent(), kNumbers / 2);
          const std::array both{
              holds, terms.IsAmong(x, ValueSet(std::move(found)))};
          EXPECT_EQ(CountValues(terms, both, std::array{x}, work), expected);
        }
      }
    }
  }
}

// Values of a few dozen each in variables of 32 bits, some below zero, a
// remainder of them zero: every triple tried by the host's own arithmetic.
TEST(ConstraintAnswersTest, ARemainderOfWideVariablesInSmallRangesIsCounted) {
  constexpr std::int64_t kFar = 20;
  constexpr std::int64_t kNear = 10;
  ConstraintTerms terms;
  const auto number = [&](std::int64_t value) {
    return terms.Number(static_cast<std::uint64_t>(value), 32);
  };
  std::vector<TermId> conditions;
  const auto within = [&](std::int64_t bound) {
    const TermId term = terms.TermOf(terms.Leaf(32));
    conditions.push_back(terms.Not(
        terms.Binary(BinaryOperator::kLessSigned, term, number(-bound))));
    conditions.push_back(terms.Not(
        terms.Binary(BinaryOperator::kLessSigned, number(bound), term)));
    return term;
  };
  const TermId limit = within(kFar);
  const TermId init = within(kNear);
  const TermId step = within(kNear);
  conditions.push_back(terms.AnyBit(step));
  conditions.push_back(terms.Equal(
      terms.Binary(
          BinaryOperator::kRemainderSigned,
          terms.Binary(BinaryOperator::kSubtract, limit, init), step),
      number(0)));
  std::uint64_t expected = 0;
  for (std::int64_t l = -kFar; l <= kFar; ++l) {
    for (std::int64_t i = -kNear; i <= kNear; ++i) {
      for (std::int64_t s = -kNear; s <= kNear; ++s) {
        expected += s != 0 && (l - i) % s == 0 ? 1 : 0;
      }
    }
  }
  RandomizeWork work = EndlessWork(kRoomy);
  const std::array asked{limit, init, step};
  EXPECT_EQ(CountValues(terms, conditions, asked, work), Natural{expected});
  DrawRng rng{RandomSeed{9}};
  const auto signed_word = [](const TermValue& value) {
    return static_cast<std::int32_t>(value.front());
  };
  for (int i = 0; i < 50; ++i) {
    const auto drawn = DrawUniformly(terms, conditions, asked, work, rng);
    ASSERT_TRUE(drawn.has_value());
    const std::int32_t by = signed_word((*drawn)[2]);
    ASSERT_NE(by, 0);
    EXPECT_EQ((signed_word((*drawn)[0]) - signed_word((*drawn)[1])) % by, 0);
  }
}

// A divisor of `width` bits made from `amount`, which is of three bits, and
// `told`, of the width and one of a few numbers.
using DivisorMaker = std::function<TermId(
    ConstraintTerms& terms, TermId amount, TermId told, std::uint32_t width)>;

// Every way a divisor comes to have at most one bit set, and some ways it may
// come to have more, by what each is.
auto DivisorForms() -> std::map<std::string, DivisorMaker> {
  using Terms = ConstraintTerms;
  using Width = std::uint32_t;
  const auto one_at = [](Terms& terms, TermId amount, Width width) {
    return terms.Binary(
        BinaryOperator::kShiftLeft, terms.Number(1, width), amount);
  };
  const auto is_odd = [](Terms& terms, TermId amount) {
    return terms.Slice(amount, 0, 1);
  };
  return {
      {"a number", [](Terms& terms, TermId, TermId,
                      Width width) { return terms.Number(4, width); }},
      {"the least signed number",
       [](Terms& terms, TermId, TermId, Width width) {
         return terms.Number(std::uint64_t{1} << (width - 1), width);
       }},
      {"zero", [](Terms& terms, TermId, TermId,
                  Width width) { return terms.Number(0, width); }},
      {"one shifted, past the width too",
       [=](Terms& terms, TermId amount, TermId, Width width) {
         return one_at(terms, amount, width);
       }},
      {"the least signed number shifted down",
       [](Terms& terms, TermId amount, TermId, Width width) {
         return terms.Binary(
             BinaryOperator::kShiftRight,
             terms.Number(std::uint64_t{1} << (width - 1), width), amount);
       }},
      {"one of two numbers",
       [=](Terms& terms, TermId amount, TermId, Width width) {
         return terms.Select(
             is_odd(terms, amount), terms.Number(2, width),
             terms.Number(8, width));
       }},
      {"two to a power",
       [](Terms& terms, TermId amount, TermId, Width width) {
         TermId power = terms.Number(1, width);
         for (Width bit = 0; bit < 3; ++bit) {
           power = terms.Select(
               terms.Slice(amount, bit, 1),
               terms.Binary(
                   BinaryOperator::kMultiply, power,
                   terms.Binary(
                       BinaryOperator::kShiftLeft, terms.Number(1, width),
                       terms.Number(std::uint64_t{1} << bit, 3))),
               power);
         }
         return power;
       }},
      {"a product, past the width too",
       [=](Terms& terms, TermId amount, TermId told, Width width) {
         return terms.Binary(
             BinaryOperator::kMultiply, one_at(terms, amount, width), told);
       }},
      {"a value another condition tells",
       [](Terms&, TermId, TermId told, Width) { return told; }},
      {"narrower, extended",
       [=](Terms& terms, TermId amount, TermId, Width width) {
         return terms.ZeroExtend(one_at(terms, amount, width - 2), width);
       }},
      {"above a part that is zero",
       [=](Terms& terms, TermId amount, TermId, Width width) {
         return terms.Concatenate(
             one_at(terms, amount, width - 2), terms.Number(0, 2));
       }},
      {"part of a wider one",
       [=](Terms& terms, TermId amount, TermId, Width width) {
         return terms.Slice(one_at(terms, amount, width + 4), 2, width);
       }},
      {"some bit of any value",
       [=](Terms& terms, TermId amount, TermId told, Width width) {
         return terms.Binary(
             BinaryOperator::kAnd, one_at(terms, amount, width),
             terms.Not(told));
       }},
      {"extended by a sign it never reaches",
       [=](Terms& terms, TermId amount, TermId, Width width) {
         return terms.SignExtend(
             one_at(terms, is_odd(terms, amount), width - 1), width);
       }},
      {"extended by a sign it may reach",
       [=](Terms& terms, TermId amount, TermId, Width width) {
         return terms.SignExtend(one_at(terms, amount, width - 2), width);
       }},
      {"shifted down beside its sign",
       [](Terms& terms, TermId amount, TermId, Width width) {
         return terms.Binary(
             BinaryOperator::kShiftRightSigned,
             terms.Number(std::uint64_t{1} << (width - 1), width), amount);
       }},
      {"no power of two", [](Terms& terms, TermId, TermId,
                             Width width) { return terms.Number(6, width); }},
      {"two bits shifted",
       [](Terms& terms, TermId amount, TermId, Width width) {
         return terms.Binary(
             BinaryOperator::kShiftLeft, terms.Number(3, width), amount);
       }},
      {"one of two numbers, one no power of two",
       [=](Terms& terms, TermId amount, TermId, Width width) {
         return terms.Select(
             is_odd(terms, amount), terms.Number(2, width),
             terms.Number(6, width));
       }}};
}

constexpr std::array kDivisions{
    BinaryOperator::kDivide, BinaryOperator::kDivideSigned,
    BinaryOperator::kRemainder, BinaryOperator::kRemainderSigned};

// A quotient and a remainder are what working them out for each value gives,
// whatever the divisor is made of, zero and the least signed number included:
// where another condition tells the divisor to be a power of two or zero, where
// it tells it may be something else, and where it divides by the divisor to
// tell it.
TEST(ConstraintAnswersTest, ADivisionIsAnsweredAsTryingEachValueDoes) {
  constexpr std::uint32_t kWidth = 4;
  constexpr std::uint32_t kAmountWidth = 3;
  constexpr std::uint64_t kValues = 1U << kWidth;
  constexpr std::uint64_t kAmounts = 1U << kAmountWidth;
  for (const auto& [form, make] : DivisorForms()) {
    for (const BinaryOperator op : kDivisions) {
      for (int telling = 0; telling < 3; ++telling) {
        SCOPED_TRACE(
            form + ", operator " + std::to_string(static_cast<int>(op)) +
            ", told in way " + std::to_string(telling));
        ConstraintTerms terms;
        const LeafId a_leaf = terms.Leaf(kWidth);
        const LeafId amount_leaf = terms.Leaf(kAmountWidth);
        const LeafId told_leaf = terms.Leaf(kWidth);
        const TermId a = terms.TermOf(a_leaf);
        const TermId amount = terms.TermOf(amount_leaf);
        const TermId told = terms.TermOf(told_leaf);
        const auto is = [&](std::uint64_t number) {
          return terms.Equal(told, terms.Number(number, kWidth));
        };
        TermId tells = terms.Or(terms.Or(is(0), is(2)), is(8));
        if (telling == 1) {
          tells = terms.Or(tells, is(6));
        } else if (telling == 2) {
          tells = terms.Not(terms.AnyBit(terms.Binary(
              BinaryOperator::kRemainder, terms.Number(8, kWidth), told)));
        }
        const std::array conditions{tells};
        const std::array asked{
            a, amount, told,
            terms.Binary(op, a, make(terms, amount, told, kWidth))};

        std::set<std::vector<TermValue>> values;
        std::uint64_t largest = 0;
        for (std::uint64_t at = 0; at < kValues * kValues * kAmounts; ++at) {
          std::vector<TermId> settled{tells};
          settled.insert(settled.end(), asked.begin(), asked.end());
          std::vector<TermId*> places;
          for (TermId& term : settled) {
            places.push_back(&term);
          }
          terms.Substitute(
              places,
              {{a_leaf, terms.Number(at % kValues, kWidth)},
               {told_leaf, terms.Number((at / kValues) % kValues, kWidth)},
               {amount_leaf,
                terms.Number(at / (kValues * kValues), kAmountWidth)}});
          if (!terms.IsHeld(settled.front(), true)) {
            continue;
          }
          std::vector<TermValue> each;
          for (const TermId term : std::span(settled).subspan(1)) {
            const auto words = terms.ConstantOf(term).value();
            each.emplace_back(words.begin(), words.end());
          }
          largest = std::max(largest, each.back().front());
          values.insert(std::move(each));
        }

        RandomizeWork work = EndlessWork(kRoomy);
        const auto listed =
            ValuesUpTo(terms, conditions, asked, values.size(), work);
        ASSERT_TRUE(listed.has_value());
        EXPECT_EQ(
            std::set<std::vector<TermValue>>(listed->begin(), listed->end()),
            values);
        EXPECT_EQ(
            CountValues(terms, conditions, asked, work),
            Natural{values.size()});
        EXPECT_EQ(
            LargestOfEach(terms, conditions, std::span(asked).last(1), work),
            std::optional(std::vector{largest}));
      }
    }
  }
}

// A division by what is a power of two wherever it is not zero takes about the
// work that the mask or the shift it comes to takes, at any width, whether the
// text of the divisor says so or another condition does.
TEST(ConstraintAnswersTest, ADivisionByAPowerOfTwoTakesTheWorkOfAMask) {
  const std::map<std::string, DivisorMaker> forms = DivisorForms();
  // What it takes to find that `answer` may be zero and may not, where `a` lies
  // in a small range, and to draw values that make it zero.
  const auto spent = [](std::uint32_t width, const auto& answer) {
    ConstraintTerms terms;
    const TermId a = terms.TermOf(terms.Leaf(width));
    const TermId amount = terms.TermOf(terms.Leaf(3));
    const TermId told = terms.TermOf(terms.Leaf(8));
    const auto number = [&](std::uint64_t value) {
      return terms.Number(value, width);
    };
    std::vector<TermId> conditions{
        terms.Not(terms.Binary(BinaryOperator::kLess, a, number(0x1234'5000))),
        terms.Binary(BinaryOperator::kLess, a, number(0x1234'6000)),
        terms.IsAmong(
            told, ValueSet(
                      {{.low = 1, .high = 2},
                       {.low = 4, .high = 4},
                       {.low = 8, .high = 8}}))};
    const TermId is_zero = terms.Not(
        terms.AnyBit(answer(terms, a, amount, terms.ZeroExtend(told, width))));
    RandomizeWork work = EndlessWork(kRoomy);
    EXPECT_EQ(
        PossibleAmong(
            terms, conditions, std::array{is_zero, terms.Not(is_zero)}, work),
        (std::vector{true, true}));
    conditions.push_back(is_zero);
    DrawRng rng{RandomSeed{19}};
    EXPECT_TRUE(
        DrawUniformly(terms, conditions, std::array{a, amount, told}, work, rng)
            .has_value());
    return work.Spent();
  };
  for (const std::uint32_t width : {32U, 64U, 128U}) {
    const auto one_at = [&](ConstraintTerms& terms, TermId amount) {
      return terms.Binary(
          BinaryOperator::kShiftLeft, terms.Number(1, width), amount);
    };
    const std::size_t of_mask =
        spent(width, [&](auto& terms, TermId a, TermId amount, TermId) {
          return terms.Binary(
              BinaryOperator::kAnd, a,
              terms.Binary(
                  BinaryOperator::kSubtract, one_at(terms, amount),
                  terms.Number(1, width)));
        });
    for (const std::string form :
         {"a number", "one of two numbers", "one shifted, past the width too",
          "two to a power", "a value another condition tells"}) {
      for (const BinaryOperator op : kDivisions) {
        SCOPED_TRACE(
            form + ", operator " + std::to_string(static_cast<int>(op)) +
            ", width " + std::to_string(width));
        const auto divided = [&](auto& terms, TermId a, TermId amount,
                                 TermId told) {
          const TermId answer =
              terms.Binary(op, a, forms.at(form)(terms, amount, told, width));
          return op == BinaryOperator::kRemainder ||
                         op == BinaryOperator::kRemainderSigned
                     ? answer
                     : terms.Binary(
                           BinaryOperator::kAnd, answer,
                           terms.Number(1, width));
        };
        EXPECT_LT(spent(width, divided), 8 * of_mask);
      }
    }
  }
}

// Entries that each take a key from a pool by a pick of their own, no two the
// same key in the same group, no two the same pick, their ranks in order and
// some read of a stamp's bits: everything ties the entries together at once.
TEST(ConstraintAnswersTest, ATableOfTiedEntriesIsDrawn) {
  constexpr std::size_t kEntries = 8;
  constexpr std::uint64_t kPool = 16;
  struct Entry {
    TermId key;
    TermId group;
    TermId rank;
    TermId stamp;
    TermId pick;
  };
  ConstraintTerms terms;
  const auto below = [&](TermId a, TermId b) {
    return terms.Binary(BinaryOperator::kLess, a, b);
  };
  const auto pooled = [](std::uint64_t at) { return (at * 7919) + 13; };
  std::vector<Entry> entries;
  std::vector<TermId> conditions;
  std::vector<TermId> asked;
  for (std::size_t i = 0; i < kEntries; ++i) {
    const auto leaf = [&](std::uint32_t width) {
      asked.push_back(terms.TermOf(terms.Leaf(width)));
      return asked.back();
    };
    const Entry entry{
        .key = leaf(28),
        .group = leaf(4),
        .rank = leaf(6),
        .stamp = leaf(16),
        .pick = leaf(32)};
    conditions.push_back(below(entry.pick, terms.Number(kPool, 32)));
    conditions.push_back(
        below(terms.Slice(entry.stamp, 6, 6), terms.Number(44, 6)));
    for (std::uint64_t at = 0; at < kPool; ++at) {
      conditions.push_back(terms.Or(
          terms.Not(terms.Equal(entry.pick, terms.Number(at, 32))),
          terms.Equal(entry.key, terms.Number(pooled(at), 28))));
    }
    for (const Entry& other : entries) {
      conditions.push_back(terms.Not(terms.And(
          terms.Equal(entry.key, other.key),
          terms.Equal(entry.group, other.group))));
      conditions.push_back(terms.Not(terms.Equal(entry.pick, other.pick)));
    }
    if (!entries.empty()) {
      conditions.push_back(terms.Not(below(entry.rank, entries.back().rank)));
    }
    entries.push_back(entry);
  }
  conditions.push_back(terms.Equal(entries[0].group, entries[1].group));
  RandomizeWork work = EndlessWork(kRoomy);
  DrawRng rng{RandomSeed{10}};
  for (int i = 0; i < 20; ++i) {
    const auto drawn = DrawUniformly(terms, conditions, asked, work, rng);
    ASSERT_TRUE(drawn.has_value());
    std::set<std::uint64_t> picks;
    std::uint64_t rank = 0;
    for (std::size_t at = 0; at < kEntries; ++at) {
      const auto word = [&](std::size_t of) {
        return (*drawn)[(at * 5) + of].front();
      };
      EXPECT_LT(word(4), kPool);
      EXPECT_EQ(word(0), pooled(word(4)));
      EXPECT_GE(word(2), rank);
      EXPECT_LT((word(3) >> 6U) & 63U, 44U);
      rank = word(2);
      picks.insert(word(4));
    }
    EXPECT_EQ(picks.size(), kEntries);
    EXPECT_EQ((*drawn)[1], (*drawn)[6]);
  }
}

// A value wider than a word is counted and drawn as any other is, compared
// whole with another and with a number, within a budget no diagram of its bits
// fits.
TEST(ConstraintAnswersTest, ValuesWiderThanAWordAreCounted) {
  constexpr std::uint32_t kWidth = 100;
  constexpr std::size_t kLessThanItsBits = 256;
  ConstraintTerms terms;
  const TermId a = terms.TermOf(terms.Leaf(kWidth));
  const TermId b = terms.TermOf(terms.Leaf(kWidth));
  RandomizeWork work = EndlessWork(kLessThanItsBits);
  const std::array asked{a, b};
  const std::vector<TermId> differ{
      terms.Not(terms.Equal(a, b)),
      terms.Not(terms.Equal(a, terms.Number(5, kWidth)))};
  const Natural all = Natural{1}.ShiftedLeft(kWidth);
  EXPECT_EQ(
      CountValues(terms, differ, asked, work),
      (all - Natural{1}) * (all - Natural{1}));
  const std::vector<TermId> same{terms.Equal(a, b)};
  EXPECT_EQ(CountValues(terms, same, asked, work), all);
  DrawRng rng{RandomSeed{11}};
  for (int i = 0; i < 20; ++i) {
    const auto unlike = DrawUniformly(terms, differ, asked, work, rng);
    ASSERT_TRUE(unlike.has_value());
    EXPECT_NE((*unlike)[0], (*unlike)[1]);
    const auto alike = DrawUniformly(terms, same, asked, work, rng);
    ASSERT_TRUE(alike.has_value());
    EXPECT_EQ((*alike)[0], (*alike)[1]);
  }
}

// Values each a number away from the one before it are one choice however many
// they are, within a budget nothing that chooses each of them fits: read signed
// or not, narrower or wider, stated either way round, and one of them not asked
// for. A cycle of them holds only where the numbers come to nothing.
TEST(ConstraintAnswersTest, ValuesAtADistanceAreOneChoice) {
  constexpr std::size_t kLinks = 40;
  constexpr std::size_t kNotAsked = 7;
  constexpr std::size_t kLessThanItsBits = 256;
  constexpr std::int64_t kLowest = -30;
  constexpr std::int64_t kHighest = 8000;
  ConstraintTerms terms;
  const auto number = [&](std::int64_t value) {
    return terms.Number(static_cast<std::uint64_t>(value), 32);
  };
  std::vector<TermId> read;
  std::vector<TermId> asked;
  std::vector<TermId> conditions;
  for (std::size_t i = 0; i < kLinks; ++i) {
    const TermId leaf = terms.TermOf(terms.Leaf(i % 3 == 0 ? 32 : 16));
    read.push_back(terms.SignExtend(leaf, 32));
    if (i != kNotAsked) {
      asked.push_back(leaf);
    }
    conditions.push_back(terms.Not(terms.Binary(
        BinaryOperator::kLessSigned, read.back(), number(-10000))));
    conditions.push_back(
        terms.Binary(BinaryOperator::kLessSigned, read.back(), number(10000)));
    if (i > 0) {
      const TermId after = terms.Binary(
          BinaryOperator::kAdd, read[i - 1],
          number(static_cast<std::int64_t>(i)));
      conditions.push_back(
          i % 2 == 0 ? terms.Equal(read[i], after)
                     : terms.Equal(after, read[i]));
    }
  }
  conditions.push_back(terms.Not(terms.Binary(
      BinaryOperator::kLessSigned, read.front(), number(kLowest))));
  conditions.push_back(
      terms.Binary(BinaryOperator::kLessSigned, read.back(), number(kHighest)));
  RandomizeWork work = EndlessWork(kLessThanItsBits);
  constexpr auto kApart = static_cast<std::int64_t>(kLinks * (kLinks - 1) / 2);
  EXPECT_EQ(
      CountValues(terms, conditions, asked, work),
      Natural{static_cast<std::uint64_t>(kHighest - kApart - kLowest)});
  DrawRng rng{RandomSeed{12}};
  for (int i = 0; i < 20; ++i) {
    const auto drawn = DrawUniformly(terms, conditions, asked, work, rng);
    ASSERT_TRUE(drawn.has_value());
    const auto first = static_cast<std::int32_t>(drawn->front().front());
    EXPECT_GE(first, kLowest);
    std::size_t at = 0;
    for (std::size_t link = 0; link < kLinks; ++link) {
      if (link == kNotAsked) {
        continue;
      }
      const auto apart = static_cast<std::int32_t>(link * (link + 1) / 2);
      EXPECT_EQ(
          (*drawn)[at++].front(), static_cast<std::uint32_t>(first + apart) &
                                      (link % 3 == 0 ? 0xFFFFFFFFU : 0xFFFFU));
    }
  }

  std::vector<TermId> closed = conditions;
  closed.push_back(terms.Equal(
      read.back(),
      terms.Binary(BinaryOperator::kAdd, read.front(), number(kApart))));
  EXPECT_EQ(
      CountValues(terms, closed, asked, work),
      CountValues(terms, conditions, asked, work));
  closed.back() = terms.Equal(
      read.back(),
      terms.Binary(BinaryOperator::kAdd, read.front(), number(kApart + 1)));
  EXPECT_EQ(CountValues(terms, closed, asked, work), Natural{});
}

// A table read at a chosen position is one select inside another for each of
// its entries, however many it has, and of conditions that hold together the
// first chooses.
TEST(ConstraintAnswersTest, APositionInALongTableIsCounted) {
  constexpr std::uint64_t kEntries = 20000;
  constexpr std::uint64_t kRepeats = 1000;
  constexpr std::uint64_t kWanted = 77;
  // Positions the outermost select gives the wanted entry whatever they hold.
  constexpr std::uint64_t kFirstGiven = 500;
  constexpr std::uint64_t kLastGiven = 1600;
  ConstraintTerms terms;
  const TermId position = terms.TermOf(terms.Leaf(15));
  TermId read = terms.Number(0, 32);
  for (std::uint64_t at = 0; at < kEntries; ++at) {
    read = terms.Select(
        terms.Equal(position, terms.Number(at, 15)),
        terms.Number(at % kRepeats, 32), read);
  }
  read = terms.Select(
      terms.And(
          terms.Not(terms.Binary(
              BinaryOperator::kLess, position, terms.Number(kFirstGiven, 15))),
          terms.Binary(
              BinaryOperator::kLess, position,
              terms.Number(kLastGiven + 1, 15))),
      terms.Number(kWanted, 32), read);
  const std::array conditions{terms.Equal(read, terms.Number(kWanted, 32))};
  RandomizeWork work = EndlessWork(kRoomy);
  const std::array asked{position};
  std::uint64_t expected = kLastGiven - kFirstGiven + 1;
  for (std::uint64_t at = kWanted; at < kEntries; at += kRepeats) {
    expected += at < kFirstGiven || at > kLastGiven ? 1 : 0;
  }
  EXPECT_EQ(CountValues(terms, conditions, asked, work), Natural{expected});
  DrawRng rng{RandomSeed{13}};
  for (int i = 0; i < 20; ++i) {
    const auto drawn = DrawUniformly(terms, conditions, asked, work, rng);
    ASSERT_TRUE(drawn.has_value());
    const std::uint64_t at = drawn->front().front();
    EXPECT_TRUE(
        (at >= kFirstGiven && at <= kLastGiven) || at % kRepeats == kWanted)
        << at;
  }
}

// Which values a condition reads is a matter of its text, and which of their
// bits tie them a matter of what is asked: one value masked into six parts,
// each two bytes whose product is small and each of more values than are
// listed, is drawn a part at a time, though one value in two billion holds all
// six.
TEST(ConstraintAnswersTest, PartsOfOneValueNothingTiesAreDrawnApart) {
  constexpr std::uint32_t kPart = 16;
  constexpr std::uint32_t kParts = 6;
  constexpr std::uint32_t kWidth = kPart * kParts;
  ConstraintTerms terms;
  const TermId value = terms.TermOf(terms.Leaf(kWidth));
  std::vector<TermId> conditions;
  for (std::uint64_t part = 0; part < kParts; ++part) {
    const TermId shifted = terms.Binary(
        BinaryOperator::kShiftRight, value, terms.Number(part * kPart, 32));
    const TermId low =
        terms.Binary(BinaryOperator::kAnd, shifted, terms.Number(0xFF, kWidth));
    const TermId high = terms.Binary(
        BinaryOperator::kShiftRight,
        terms.Binary(
            BinaryOperator::kAnd, shifted, terms.Number(0xFF00, kWidth)),
        terms.Number(8, 32));
    const TermId product = terms.Binary(
        BinaryOperator::kAnd,
        terms.Binary(BinaryOperator::kMultiply, low, high),
        terms.Number(0xFF, kWidth));
    conditions.push_back(
        terms.Binary(BinaryOperator::kLess, product, terms.Number(4, kWidth)));
  }
  RandomizeWork work = EndlessWork(kCramped);
  DrawRng rng{RandomSeed{6}};
  for (int i = 0; i < 20; ++i) {
    const auto drawn =
        DrawUniformly(terms, conditions, std::array{value}, work, rng);
    ASSERT_TRUE(drawn.has_value());
    const TermValue& words = drawn->front();
    for (std::uint32_t part = 0; part < kParts; ++part) {
      const std::uint32_t first = part * kPart;
      const std::uint64_t bytes = words.at(first / 64) >> (first % 64);
      EXPECT_LT(((bytes & 0xFF) * ((bytes >> 8U) & 0xFF)) % 256, 4U);
    }
  }
}

// Where no way of giving each solution an equal chance fits the budget, a draw
// says so, gives a solution all the same, and gives different ones about as
// often as they are due: three rows of five symbols, none twice in a row or a
// column, of which 360 in 552 hold two Latin squares of two symbols and the
// rest none. Each has as many ways as its first cell says to complete a value
// that is not asked for, which weighs nothing. Each of five bits beside them
// may be set only where the first row is one of 120, so one draw in 25 sets
// some bit, where a guess of each bit in turn sets one far more often.
TEST(ConstraintAnswersTest, SolutionsNoBudgetCountsAreAllGiven) {
  constexpr std::size_t kRows = 3;
  constexpr std::size_t kSymbols = 5;
  constexpr int kDraws = 120;
  ConstraintTerms terms;
  std::vector<TermId> cells;
  std::vector<TermId> conditions;
  for (std::size_t at = 0; at < kRows * kSymbols; ++at) {
    const TermId cell = terms.TermOf(terms.Leaf(3));
    conditions.push_back(
        terms.Binary(BinaryOperator::kLess, cell, terms.Number(kSymbols, 3)));
    for (std::size_t other = 0; other < at; ++other) {
      if (at / kSymbols == other / kSymbols ||
          at % kSymbols == other % kSymbols) {
        conditions.push_back(terms.Not(terms.Equal(cells[other], cell)));
      }
    }
    cells.push_back(cell);
  }
  conditions.push_back(terms.Not(terms.Binary(
      BinaryOperator::kLess, terms.ZeroExtend(cells.front(), 8),
      terms.TermOf(terms.Leaf(8)))));
  std::vector<TermId> asked = cells;
  for (std::size_t first = 0; first < kSymbols; ++first) {
    const TermId bit = terms.TermOf(terms.Leaf(1));
    for (std::size_t column = 0; column < kSymbols; ++column) {
      conditions.push_back(terms.Or(
          terms.Not(bit),
          terms.Equal(
              cells[column], terms.Number((first + column) % kSymbols, 3))));
    }
    asked.push_back(bit);
  }

  RandomizeWork work = EndlessWork(kCramped);
  DrawRng rng{RandomSeed{15}};
  std::uint64_t set = 0;
  Cell none{.expected = kDraws * 192.0 / 552.0};
  Cell two{.expected = kDraws * 360.0 / 552.0};
  std::vector<Cell> first_cell(
      kSymbols, {.expected = double{kDraws} / kSymbols});
  for (int i = 0; i < kDraws; ++i) {
    const auto drawn =
        ValuesToDraw(terms, conditions, asked, work).Draw(rng, work);
    ASSERT_TRUE(drawn.has_value());
    EXPECT_FALSE(drawn->uniform);
    const auto symbol = [&](std::size_t row, std::size_t column) {
      return drawn->values[(row * kSymbols) + column].front();
    };
    int inside = 0;
    for (std::size_t row = 0; row < kRows; ++row) {
      std::set<std::uint64_t> along;
      for (std::size_t column = 0; column < kSymbols; ++column) {
        along.insert(symbol(row, column));
        for (std::size_t above = 0; above < row; ++above) {
          EXPECT_NE(symbol(above, column), symbol(row, column));
          for (std::size_t left = 0; left < column; ++left) {
            inside += symbol(above, left) == symbol(row, column) &&
                              symbol(above, column) == symbol(row, left)
                          ? 1
                          : 0;
          }
        }
      }
      EXPECT_EQ(along.size(), kSymbols);
      EXPECT_LT(*along.rbegin(), kSymbols);
    }
    EXPECT_TRUE(inside == 0 || inside == 2) << inside;
    (inside == 0 ? none : two).seen += 1;
    first_cell.at(symbol(0, 0)).seen += 1;
    for (std::size_t i = cells.size(); i < asked.size(); ++i) {
      set += drawn->values[i].front();
    }
  }
  // About five are due, and 14 lie four standard deviations above that.
  EXPECT_LT(set, 14U);
  EXPECT_LT(ChiSquaredDeviate(std::array{none, two}), 4.0) << none.seen;
  EXPECT_LT(ChiSquaredDeviate(first_cell), 4.0);
}

// Values drawn before one that is not asked for are held to what some value of
// it can complete, and to no one value of it: of two values whose product is
// large, about half of all pairs, and a third that is to differ from the low
// bits of the first, the low bits are each number as often as any other.
TEST(ConstraintAnswersTest, AValueNotAskedForIsNotTakenToBeZero) {
  constexpr std::uint32_t kWidth = 32;
  constexpr int kDraws = 400;
  ConstraintTerms terms;
  const TermId x = terms.TermOf(terms.Leaf(kWidth));
  const TermId y = terms.TermOf(terms.Leaf(kWidth));
  const TermId later = terms.TermOf(terms.Leaf(2));
  const std::array conditions{
      terms.Not(terms.Binary(
          BinaryOperator::kLess, terms.Binary(BinaryOperator::kMultiply, x, y),
          terms.Number(std::uint64_t{1} << (kWidth - 1), kWidth))),
      terms.Not(terms.Equal(
          terms.ZeroExtend(later, kWidth),
          terms.Binary(BinaryOperator::kAnd, x, terms.Number(3, kWidth))))};
  RandomizeWork work = EndlessWork(kRoomy);
  DrawRng rng{RandomSeed{16}};
  std::vector<Cell> low(4, {.expected = kDraws / 4.0});
  for (int i = 0; i < kDraws; ++i) {
    const auto drawn =
        DrawUniformly(terms, conditions, std::array{x, y}, work, rng);
    ASSERT_TRUE(drawn.has_value());
    low.at(drawn->front().front() & 3U).seen += 1;
  }
  EXPECT_LT(ChiSquaredDeviate(low), 4.0) << low.front().seen;
}

// One question after another of a call is answered, however many of them are
// each too hard to give every solution an equal chance: forty squares of six
// symbols, none twice in a row or a column.
TEST(ConstraintAnswersTest, ManyHardQuestionsAreAllAnswered) {
  const lyra::base::SourceLocationScope written(lyra::test::kWrittenAt);
  constexpr std::size_t kSymbols = 6;
  constexpr int kSquares = 40;
  ConstraintTerms terms;
  std::vector<TermId> cells;
  std::vector<TermId> conditions;
  for (std::size_t at = 0; at < kSymbols * kSymbols; ++at) {
    const TermId cell = terms.TermOf(terms.Leaf(3));
    conditions.push_back(
        terms.Binary(BinaryOperator::kLess, cell, terms.Number(kSymbols, 3)));
    for (std::size_t other = 0; other < at; ++other) {
      if (at / kSymbols == other / kSymbols ||
          at % kSymbols == other % kSymbols) {
        conditions.push_back(terms.Not(terms.Equal(cells[other], cell)));
      }
    }
    cells.push_back(cell);
  }
  RandomizeWork work(
      {.nodes = std::size_t{1} << 18U, .work = kWorkOfAQuestion},
      4 * kWorkOfAQuestion);
  DrawRng rng{RandomSeed{17}};
  for (int square = 0; square < kSquares; ++square) {
    SCOPED_TRACE("square " + std::to_string(square));
    EXPECT_TRUE(ValuesToDraw(terms, conditions, cells, work)
                    .Draw(rng, work)
                    .has_value());
  }
}

// However many values a sum is of, they are drawn alike where most of what they
// may be meets its bound, though the sums they reach are too many to count and
// a draw of them all costs much.
TEST(ConstraintAnswersTest, AVeryLongSumMostDrawsMeetIsDrawnAlike) {
  constexpr std::uint32_t kValues = 20'000;
  ConstraintTerms terms;
  std::vector<TermId> values;
  TermId sum = terms.Number(0, 32);
  for (std::uint32_t i = 0; i < kValues; ++i) {
    values.push_back(terms.TermOf(terms.Leaf(8)));
    sum = terms.Binary(
        BinaryOperator::kAdd, sum, terms.ZeroExtend(values.back(), 32));
  }
  const std::array conditions{
      terms.Binary(BinaryOperator::kLess, sum, terms.Number(3'000'000, 32))};
  RandomizeWork work = EndlessWork(std::size_t{1} << 18U);
  DrawRng rng{RandomSeed{18}};
  EXPECT_TRUE(DrawUniformly(terms, conditions, values, work, rng).has_value());
}

// Stating a question over the bits of its values is work too, which follows
// how much there is to state and not how little of it decides the answer: of
// each product only the lowest bit is asked anything of, which one gate gives.
TEST(ConstraintAnswersTest, StatingAQuestionInBitsIsSpent) {
  constexpr std::uint32_t kWidth = 64;
  constexpr std::size_t kProducts = 8;
  ConstraintTerms terms;
  std::vector<TermId> values;
  std::vector<TermId> conditions;
  for (std::size_t i = 0; i < kProducts; ++i) {
    const TermId x = terms.TermOf(terms.Leaf(kWidth));
    const TermId y = terms.TermOf(terms.Leaf(kWidth));
    conditions.push_back(terms.Equal(
        terms.Binary(
            BinaryOperator::kAnd, terms.Binary(BinaryOperator::kMultiply, x, y),
            terms.Number(1, kWidth)),
        terms.Number(1, kWidth)));
    values.insert(values.end(), {x, y});
  }
  RandomizeWork work = EndlessWork(kRoomy);
  EXPECT_FALSE(ValuesUpTo(terms, conditions, values, 1, work).has_value());
  // A product takes some 20'000 gates, four of which are made in a visit.
  EXPECT_GT(work.Spent(), kProducts * 5000);
}

// A question that takes more than the work left stops the call, and never
// answers that there is no solution: of two values of 32 bits whose product is
// two primes', the values there are, one there is, and the largest of each.
TEST(ConstraintAnswersTest, AQuestionPastTheWorkLeftStops) {
  const lyra::base::SourceLocationScope written(lyra::test::kWrittenAt);
  constexpr std::uint32_t kWidth = 64;
  constexpr std::uint64_t kProduct = 2654435761U * std::uint64_t{2147483647U};
  ConstraintTerms terms;
  const TermId x = terms.TermOf(terms.Leaf(32));
  const TermId y = terms.TermOf(terms.Leaf(32));
  const std::array conditions{terms.Equal(
      terms.Binary(
          BinaryOperator::kMultiply, terms.ZeroExtend(x, kWidth),
          terms.ZeroExtend(y, kWidth)),
      terms.Number(kProduct, kWidth))};
  const std::array asked{x, y};
  const std::array<std::function<void(RandomizeWork&)>, 5> questions{
      [&](RandomizeWork& work) {
        DrawRng rng{RandomSeed{14}};
        std::ignore = DrawUniformly(terms, conditions, asked, work, rng);
      },
      [&](RandomizeWork& work) {
        std::ignore = ValuesUpTo(terms, conditions, asked, 2, work);
      },
      [&](RandomizeWork& work) {
        std::ignore = LargestOfEach(terms, conditions, asked, work);
      },
      [&](RandomizeWork& work) {
        std::ignore = PossibleAmong(terms, {}, conditions, work);
      },
      [&](RandomizeWork& work) {
        std::ignore = KeptAmong(terms, {}, conditions, work);
      }};
  for (std::size_t i = 0; i < questions.size(); ++i) {
    SCOPED_TRACE("question " + std::to_string(i));
    // Whether or not some of the same work was done by a call before.
    for (int again = 0; again < 2; ++again) {
      RandomizeWork work({.nodes = kRoomy, .work = 25'000}, 100'000);
      try {
        questions.at(i)(work);
        ADD_FAILURE() << "answered within " << work.Spent();
      } catch (const lyra::SimulationError& error) {
        EXPECT_EQ(error.CausedBy(), lyra::SimulationError::Cause::kTheTool);
      }
    }
  }
}

// An answer that is kept spends what working it out did, so what a call has
// left for its next question does not depend on what was worked out before it.
TEST(ConstraintAnswersTest, AKeptAnswerSpendsWhatWorkingItOutDid) {
  ConstraintTerms terms;
  const TermId x = terms.TermOf(terms.Leaf(8));
  const TermId y = terms.TermOf(terms.Leaf(8));
  const std::array conditions{terms.Binary(
      BinaryOperator::kLess, terms.Binary(BinaryOperator::kMultiply, x, y),
      terms.Number(77, 8))};
  const std::array asked{x, y};
  RandomizeWork first = EndlessWork(kRoomy);
  const auto count = CountValues(terms, conditions, asked, first);
  ASSERT_TRUE(count.has_value());
  ASSERT_GT(first.Spent(), 1000U);
  RandomizeWork again = EndlessWork(kRoomy);
  EXPECT_EQ(CountValues(terms, conditions, asked, again), count);
  EXPECT_EQ(again.Spent(), first.Spent());
}

// Slots of a table, each of which may take its bound from an earlier one it
// names and hold a number below that bound, so that every slot is tied to every
// other: too many solutions to count within little, of which draws that leave
// out the bounds are kept often enough.
struct TiedSlots {
  // The width of a bound, a number below one taking half as many bits.
  std::uint32_t bound_width = 12;
  // The width of the name of an earlier slot. The more of its numbers name one,
  // the more often a draw that leaves out the bounds breaks one.
  std::uint32_t name_width = 3;
  // Whether each slot may hold a number.
  std::vector<bool> may_hold;

  // States a table of its own in `terms`.
  void AddTo(
      ConstraintTerms& terms, std::vector<TermId>& conditions,
      std::vector<TermId>& asked) const {
    const std::uint32_t number_width = bound_width / 2;
    const auto implies = [&](TermId a, TermId b) {
      conditions.push_back(terms.Or(terms.Not(a), b));
    };
    std::vector<TermId> bounds;
    for (const bool may : may_hold) {
      const TermId linked = terms.TermOf(terms.Leaf(1));
      const TermId named = terms.TermOf(terms.Leaf(name_width));
      const TermId bound = terms.TermOf(terms.Leaf(bound_width));
      const TermId holds = terms.TermOf(terms.Leaf(1));
      const TermId number = terms.TermOf(terms.Leaf(number_width));
      if (!may) {
        conditions.push_back(terms.Not(holds));
      }
      implies(terms.Not(holds), terms.Not(terms.AnyBit(number)));
      implies(
          holds, terms.Binary(
                     BinaryOperator::kLess,
                     terms.ZeroExtend(number, bound_width), bound));
      const std::size_t named_at_most =
          std::min(bounds.size(), std::size_t{1} << name_width);
      for (std::size_t earlier = 0; earlier < named_at_most; ++earlier) {
        implies(
            terms.And(
                linked, terms.Equal(named, terms.Number(earlier, name_width))),
            terms.Equal(bound, bounds[earlier]));
      }
      bounds.push_back(bound);
      asked.insert(asked.end(), {linked, named, bound, holds, number});
    }
  }
};

// The work of drawing once from `tables`, all stated in one question.
auto WorkToDraw(std::span<const TiedSlots> tables) -> std::size_t {
  ConstraintTerms terms;
  std::vector<TermId> conditions;
  std::vector<TermId> asked;
  for (const TiedSlots& table : tables) {
    table.AddTo(terms, conditions, asked);
  }
  RandomizeWork work = EndlessWork(std::size_t{1} << 18U);
  DrawRng rng{RandomSeed{20}};
  EXPECT_TRUE(DrawUniformly(terms, conditions, asked, work, rng).has_value());
  return work.Spent();
}

// A question draws can answer at once costs about what drawing does, and none
// of what counting its solutions would.
TEST(ConstraintAnswersTest, AQuestionDrawsAnswerIsNotCountedFirst) {
  // Counting even one of these takes some hundreds of thousands.
  constexpr std::size_t kFewVisits = 60'000;
  for (const std::size_t slots : {4U, 6U, 8U}) {
    SCOPED_TRACE(std::to_string(slots) + " slots");
    const std::array table{
        TiedSlots{.may_hold = std::vector<bool>(slots, true)}};
    EXPECT_LT(WorkToDraw(table), kFewVisits);
  }
}

// A question of which one draw in some hundreds is kept is answered by drawing
// that long, however much was spent before on counts that were given up.
TEST(ConstraintAnswersTest, DrawsSeldomKeptStillAnswerAQuestion) {
  // Going on to the question's whole budget takes four times as many.
  constexpr std::size_t kMostVisits = 1'000'000;
  for (const std::size_t slots : {17U, 18U}) {
    for (std::size_t none = 0; none < slots; none += 3) {
      SCOPED_TRACE(std::format("{} slots, none in {}", slots, none));
      TiedSlots table{
          .name_width = 4, .may_hold = std::vector<bool>(slots, true)};
      table.may_hold[none] = false;
      EXPECT_LT(WorkToDraw(std::array{table}), kMostVisits);
    }
  }
}

// A question no values answer is told so without drawing the parts that some
// do.
TEST(ConstraintAnswersTest, APartWithNoSolutionLeavesTheOthersUndrawn) {
  ConstraintTerms terms;
  std::vector<TermId> conditions;
  std::vector<TermId> asked;
  TiedSlots{.may_hold = {true, true, false, true}}.AddTo(
      terms, conditions, asked);
  // Four values that differ, of three numbers.
  std::vector<TermId> crowded;
  for (int i = 0; i < 4; ++i) {
    const TermId value = terms.TermOf(terms.Leaf(2));
    conditions.push_back(
        terms.Binary(BinaryOperator::kLess, value, terms.Number(3, 2)));
    for (const TermId before : crowded) {
      conditions.push_back(terms.Not(terms.Equal(value, before)));
    }
    crowded.push_back(value);
  }
  asked.insert(asked.end(), crowded.begin(), crowded.end());
  RandomizeWork work = EndlessWork(kRoomy);
  const ValuesToDraw values(terms, conditions, asked, work);
  const std::size_t before = work.Spent();
  DrawRng rng{RandomSeed{23}};
  EXPECT_FALSE(values.Draw(rng, work).has_value());
  EXPECT_EQ(work.Spent(), before);
}

// Parts of a question that say the same are worked out once, whatever stands
// between them, and parts that differ cost their sum.
TEST(ConstraintAnswersTest, PartsThatSayTheSameAreWorkedOutOnce) {
  const TiedSlots one{.may_hold = {true, false, true, true, true, true}};
  const TiedSlots other{.may_hold = {true, true, false, true, true, true}};
  const std::size_t of_one = WorkToDraw(std::array{one});
  const std::size_t of_other = WorkToDraw(std::array{other});
  EXPECT_LT(
      WorkToDraw(std::array{one, other, one, one, other, one, other, one}),
      // Stating a part and drawing from it is paid each time it stands there.
      3 * (of_one + of_other));
}

// Draws of a question are the same, and spend and stop the same, whether its
// parts were worked out for it or for others that stand in other questions.
TEST(ConstraintAnswersTest, APartWorkedOutForAnotherQuestionChangesNoDraw) {
  const lyra::base::SourceLocationScope written(lyra::test::kWrittenAt);
  // Of a width no other case asks about, so that none was worked out before.
  const TiedSlots watched{
      .bound_width = 14, .may_hold = {true, true, false, true}};
  const TiedSlots beside{
      .bound_width = 14, .may_hold = {true, false, true, true}};
  struct Drawn {
    std::vector<std::vector<TermValue>> values;
    std::size_t spent = 0;
    auto operator==(const Drawn&) const -> bool = default;
  };
  // Of a problem whose other values are stated `idle` ways.
  const auto drawn = [&](std::uint64_t idle, std::size_t limit) {
    ConstraintTerms terms;
    std::vector<TermId> conditions;
    std::vector<TermId> asked;
    watched.AddTo(terms, conditions, asked);
    beside.AddTo(terms, conditions, asked);
    const TermId state = terms.TermOf(terms.Leaf(8));
    conditions.push_back(terms.Equal(state, terms.Number(idle, 8)));
    const QuestionBudget planned{
        .nodes = std::size_t{1} << 18U, .work = kWorkOfAQuestion};
    RandomizeWork work = RandomizeWork(planned, limit).EachPlanning(planned);
    DrawRng rng{RandomSeed{21}};
    Drawn out;
    for (int i = 0; i < 10; ++i) {
      out.values.push_back(
          DrawUniformly(terms, conditions, asked, work, rng).value());
    }
    out.spent = work.Spent();
    return out;
  };
  constexpr std::size_t kEndless = std::numeric_limits<std::size_t>::max();
  // The first works the parts out, and the others meet them again.
  const Drawn first = drawn(1, kEndless);
  for (const std::uint64_t idle : {2U, 3U, 1U}) {
    EXPECT_TRUE(drawn(idle, kEndless) == first) << idle;
  }
  EXPECT_NO_THROW(drawn(4, first.spent));
  EXPECT_THROW(drawn(5, first.spent - 1), lyra::SimulationError);
}

// Whether values can all differ is what trying every number for each finds,
// whatever ranges they may be in, up to the greatest number of a word.
TEST(ConstraintAnswersTest, ValuesDifferWhereEachHasANumberOfItsOwn) {
  constexpr std::uint64_t kGreatest = std::numeric_limits<std::uint64_t>::max();
  EXPECT_TRUE(CanAllDiffer({}));
  EXPECT_FALSE(CanAllDiffer(std::array{ValueSet::Of(1), ValueSet{}}));
  constexpr std::uint64_t kNumbers = 7;
  int differing = 0;
  constexpr int kProblems = 2000;
  for (int problem = 0; problem < kProblems; ++problem) {
    DrawRng make{RandomSeed{static_cast<std::uint32_t>(problem)}};
    // The numbers are the least of a word or the greatest.
    const std::uint64_t least = problem % 2 == 0 ? 0 : kGreatest - kNumbers + 1;
    std::vector<ValueSet> domains;
    for (std::uint64_t i = 1 + DrawBelow(make, kNumbers); i-- > 0;) {
      std::vector<ValueRange> ranges;
      for (std::uint64_t j = 1 + DrawBelow(make, 2); j-- > 0;) {
        const std::uint64_t low = DrawBelow(make, kNumbers);
        const std::uint64_t high = low + DrawBelow(make, kNumbers - low);
        ranges.push_back({.low = least + low, .high = least + high});
      }
      domains.emplace_back(std::move(ranges));
    }
    const std::function<bool(std::size_t, std::set<std::uint64_t>)> tried =
        [&](std::size_t value, std::set<std::uint64_t> taken) {
          if (value == domains.size()) {
            return true;
          }
          for (std::uint64_t i = 0; i < kNumbers; ++i) {
            if (domains[value].Contains(least + i) &&
                taken.insert(least + i).second) {
              if (tried(value + 1, taken)) {
                return true;
              }
              taken.erase(least + i);
            }
          }
          return false;
        };
    const bool expected = tried(0, {});
    EXPECT_EQ(CanAllDiffer(domains), expected) << "problem " << problem;
    differing += expected ? 1 : 0;
  }
  // Both answers are met often.
  EXPECT_GT(differing, kProblems / 10);
  EXPECT_LT(differing, kProblems - (kProblems / 10));
}

// Values each in one of some ranges, picked one value at a time while the rest
// can still be completed.
struct RangesToPick {
  std::uint32_t width = 32;
  std::vector<ValueRange> ranges;
  // What more is asked of the values.
  std::function<void(
      ConstraintTerms&, const std::vector<TermId>&, std::vector<TermId>&)>
      state;
};

// Picks a range for each of `count` values, the first that can still be, and
// answers how many values lie in each and what that spent past beginning.
struct Picked {
  std::vector<std::size_t> in_range;
  std::size_t beginning = 0;
  std::size_t picking = 0;
};
auto PickRanges(const RangesToPick& of, std::size_t count) -> Picked {
  ConstraintTerms terms;
  std::vector<TermId> x;
  std::vector<TermId> conditions;
  std::vector<TermId> candidates;
  for (std::size_t i = 0; i < count; ++i) {
    x.push_back(terms.TermOf(terms.Leaf(of.width)));
    conditions.push_back(terms.IsAmong(x.back(), ValueSet(of.ranges)));
    for (const ValueRange& range : of.ranges) {
      candidates.push_back(terms.IsAmong(x.back(), ValueSet::Of(range)));
    }
  }
  of.state(terms, x, conditions);
  RandomizeWork work = EndlessWork(kRoomy);
  HeldConditions held(terms, conditions, candidates, work);
  Picked out{.in_range = std::vector<std::size_t>(of.ranges.size(), 0)};
  for (std::size_t i = 0; i < count; ++i) {
    std::size_t range = 0;
    while (range < of.ranges.size() &&
           !held.Take(candidates[(i * of.ranges.size()) + range])) {
      ++range;
    }
    if (range == of.ranges.size()) {
      ADD_FAILURE() << "value " << i << " of " << count << " fits no range";
      return out;
    }
    ++out.in_range[range];
    if (i == 0) {
      out.beginning = work.Spent();
    }
  }
  out.picking = work.Spent() - out.beginning;
  return out;
}

void StateAllDiffer(
    ConstraintTerms& terms, const std::vector<TermId>& x,
    std::vector<TermId>& conditions) {
  for (std::size_t i = 0; i < x.size(); ++i) {
    for (std::size_t j = 0; j < i; ++j) {
      conditions.push_back(terms.Not(terms.Equal(x[i], x[j])));
    }
  }
}
void StateAscending(
    ConstraintTerms& terms, const std::vector<TermId>& x,
    std::vector<TermId>& conditions) {
  for (std::size_t i = 1; i < x.size(); ++i) {
    conditions.push_back(terms.Binary(BinaryOperator::kLess, x[i - 1], x[i]));
  }
}

// Values that all differ fill a range of few numbers and go on in the others,
// whether or not the ranges share numbers and whatever else is asked of the
// values. As many values as there are numbers are all placed.
TEST(ConstraintAnswersTest, ValuesThatDifferFillShortRanges) {
  const std::vector<ValueRange> apart{
      {.low = 0, .high = 19}, {.low = 100, .high = 119}};
  const std::vector<ValueRange> overlapping{
      {.low = 0, .high = 19}, {.low = 10, .high = 29}};
  const std::vector<ValueRange> row{
      {.low = 0, .high = 9},
      {.low = 5, .high = 14},
      {.low = 10, .high = 19},
      {.low = 15, .high = 24}};
  EXPECT_EQ(
      PickRanges({.ranges = apart, .state = StateAllDiffer}, 32).in_range,
      (std::vector<std::size_t>{20, 12}));
  EXPECT_EQ(
      PickRanges({.ranges = apart, .state = StateAllDiffer}, 40).in_range,
      (std::vector<std::size_t>{20, 20}));
  EXPECT_EQ(
      PickRanges({.ranges = overlapping, .state = StateAllDiffer}, 30).in_range,
      (std::vector<std::size_t>{20, 10}));
  EXPECT_EQ(
      PickRanges({.ranges = row, .state = StateAllDiffer}, 25).in_range,
      (std::vector<std::size_t>{10, 5, 5, 5}));
  EXPECT_EQ(
      PickRanges({.ranges = apart, .state = StateAscending}, 32).in_range,
      (std::vector<std::size_t>{20, 12}));
  const auto differ_under_a_total = [](ConstraintTerms& terms,
                                       const std::vector<TermId>& x,
                                       std::vector<TermId>& conditions) {
    StateAllDiffer(terms, x, conditions);
    TermId total = x.front();
    for (const TermId value : std::span(x).subspan(1)) {
      total = terms.Binary(BinaryOperator::kAdd, total, value);
    }
    // The twenty least numbers of the first range and six of the second.
    conditions.push_back(
        terms.Binary(BinaryOperator::kLess, total, terms.Number(820, 32)));
  };
  EXPECT_EQ(
      PickRanges({.ranges = apart, .state = differ_under_a_total}, 26).in_range,
      (std::vector<std::size_t>{20, 6}));
}

// Every pick goes on from what was worked out once, so all of them together
// cost a few times that, where working it out again for each would cost it as
// many times as there are values.
TEST(ConstraintAnswersTest, PickingCostsAFewTimesWhatItBeginsFrom) {
  const std::vector<ValueRange> roomy{
      {.low = 0, .high = 999}, {.low = 5000, .high = 9999}};
  for (const auto& state : {StateAscending, StateAllDiffer}) {
    for (const std::size_t count : {16U, 64U}) {
      const Picked picked =
          PickRanges({.ranges = roomy, .state = state}, count);
      EXPECT_LT(picked.picking, 4 * picked.beginning) << count;
    }
  }
}

// What one call was answered helps another that asks the same, and is never
// taken for what the other has asked itself.
TEST(ConstraintAnswersTest, CallsThatPickInTurnHoldTheirOwnItems) {
  ConstraintTerms terms;
  const TermId x = terms.TermOf(terms.Leaf(8));
  const auto in = [&](std::uint64_t low, std::uint64_t high) {
    return terms.IsAmong(x, ValueSet::Of({.low = low, .high = high}));
  };
  const TermId wide = in(0, 199);
  const TermId narrower = in(0, 99);
  const TermId least = in(0, 9);
  const TermId next = in(10, 19);
  const std::vector<TermId> candidates{wide, narrower, least, next};
  RandomizeWork work = EndlessWork(kRoomy);
  HeldConditions one(terms, {}, candidates, work);
  HeldConditions other(terms, {}, candidates, work);
  EXPECT_TRUE(one.Take(wide));
  EXPECT_TRUE(one.Take(narrower));
  EXPECT_TRUE(other.Take(wide));
  EXPECT_TRUE(other.Take(narrower));
  EXPECT_TRUE(other.Take(least));
  EXPECT_TRUE(one.Take(least));
  EXPECT_FALSE(one.Take(next));
  EXPECT_FALSE(other.Take(next));
}

// Every solution of a question draws answer is given as often as any other,
// however few of the draws that reach it are kept.
TEST(ConstraintAnswersTest, SolutionsThatDrawsAnswerAreEquallyLikely) {
  constexpr std::size_t kDrawsOfEach = 40;
  constexpr std::size_t kMostListed = 2000;
  const TiedSlots table{.bound_width = 2, .may_hold = {true, true}};
  ConstraintTerms terms;
  std::vector<TermId> conditions;
  std::vector<TermId> asked;
  table.AddTo(terms, conditions, asked);
  RandomizeWork work = EndlessWork(kRoomy);
  // One name for each slot, so that few enough solutions are left to list.
  conditions.push_back(terms.Not(terms.AnyBit(asked[1])));
  conditions.push_back(terms.Not(terms.AnyBit(asked[6])));
  const auto listed =
      ValuesUpTo(terms, conditions, asked, kMostListed, work).value();
  std::map<std::vector<TermValue>, Cell> times;
  for (const std::vector<TermValue>& values : listed) {
    times.emplace(values, Cell{.expected = kDrawsOfEach});
  }
  DrawRng rng{RandomSeed{22}};
  for (std::size_t i = 0; i < kDrawsOfEach * listed.size(); ++i) {
    times.at(DrawUniformly(terms, conditions, asked, work, rng).value()).seen +=
        1;
  }
  std::vector<Cell> cells;
  for (const auto& [values, cell] : times) {
    cells.push_back(cell);
  }
  EXPECT_GT(cells.size(), 50U);
  EXPECT_LT(ChiSquaredDeviate(cells), 4.0);
}

}  // namespace
