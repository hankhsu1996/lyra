#include "lyra/runtime/constraint_answers.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <format>
#include <functional>
#include <gtest/gtest.h>
#include <limits>
#include <map>
#include <optional>
#include <set>
#include <span>
#include <string>
#include <tuple>
#include <utility>
#include <vector>

#include "lyra/base/simulation_error.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/randomize_work.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/value_set.hpp"
#include "tests/base/written_at.hpp"
#include "tests/framework/chi_squared.hpp"

namespace {

using lyra::runtime::BinaryOperator;
using lyra::runtime::ConstraintTerms;
using lyra::runtime::CountValues;
using lyra::runtime::DrawBelow;
using lyra::runtime::DrawRng;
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
    const auto value = [&]() -> TermId {
      return pick(4) == 0 ? terms.Number(pick(1U << kRead), kRead)
                          : read[pick(read.size())];
    };
    const auto computed = [&]() -> TermId {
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
    const auto related = [&]() -> TermId {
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
