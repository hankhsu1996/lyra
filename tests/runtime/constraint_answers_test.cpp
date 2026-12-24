#include "lyra/runtime/constraint_answers.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <gtest/gtest.h>
#include <optional>
#include <set>
#include <string>
#include <vector>

#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/rng.hpp"

namespace {

using lyra::runtime::BinaryOperator;
using lyra::runtime::ConstraintTerms;
using lyra::runtime::CountValues;
using lyra::runtime::DrawRng;
using lyra::runtime::DrawValues;
using lyra::runtime::KeptAmong;
using lyra::runtime::LargestOfEach;
using lyra::runtime::LeafId;
using lyra::runtime::LeafTerms;
using lyra::runtime::Natural;
using lyra::runtime::PossibleAmong;
using lyra::runtime::RandomSeed;
using lyra::runtime::TermId;
using lyra::runtime::TermValue;
using lyra::runtime::ValuesUpTo;

constexpr std::size_t kRoomy = std::size_t{1} << 16U;
constexpr std::size_t kCramped = 4;

// What a draw returns follows from the question and the generator alone (LRM
// 18.14): the draws that work the answer out return what later ones do once it
// is kept, asked of another problem that states other things around it, and
// what ones after them do once so much else has been asked that it is not.
TEST(ConstraintAnswersTest, ADrawDependsOnlyOnTheSeed) {
  for (const std::size_t budget : {kRoomy, kCramped}) {
    SCOPED_TRACE("budget " + std::to_string(budget));
    const auto sequence = [&](int stated_before) {
      ConstraintTerms terms;
      TermId around = terms.Bool(true);
      for (int i = 0; i < stated_before; ++i) {
        around = terms.And(around, terms.AnyBit(terms.TermOf(terms.Leaf(8))));
      }
      EXPECT_TRUE(PossibleAmong(terms, {}, std::array{around}).front());
      const TermId x = terms.TermOf(terms.Leaf(6));
      const TermId y = terms.TermOf(terms.Leaf(6));
      // 2560 pairs of 4096, too many to list where the budget is cramped.
      const std::array conditions{terms.Binary(
          BinaryOperator::kLess, terms.Binary(BinaryOperator::kAdd, x, y),
          terms.Number(40, 6))};
      DrawRng rng{RandomSeed{3}};
      std::vector<std::vector<TermValue>> values;
      for (int i = 0; i < 50; ++i) {
        values.push_back(
            DrawValues(terms, conditions, std::array{x, y}, budget, rng)
                .value());
      }
      return values;
    };
    const std::vector<std::vector<TermValue>> first = sequence(0);
    EXPECT_EQ(sequence(7), first);
    // Each answer holds where every bit of the value asked for comes from,
    // tens of megabytes of it.
    ConstraintTerms large;
    DrawRng rng{RandomSeed{4}};
    for (std::uint64_t i = 0; i < 6; ++i) {
      const TermId number = large.Number(i, 1U << 20U);
      EXPECT_EQ(
          DrawValues(large, {}, std::array{number}, budget, rng)
              .value()
              .front()
              .front(),
          i);
    }
    EXPECT_EQ(sequence(0), first);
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
    const auto listed = ValuesUpTo(terms, conditions, asked, values.size());
    ASSERT_TRUE(listed.has_value());
    EXPECT_EQ(listed->size(), values.size());
    EXPECT_EQ(
        std::set<std::vector<TermValue>>(listed->begin(), listed->end()),
        values);
    if (!values.empty()) {
      EXPECT_EQ(
          ValuesUpTo(terms, conditions, asked, values.size() - 1),
          std::nullopt);
    }
    EXPECT_EQ(
        CountValues(terms, conditions, asked, kRoomy), Natural{values.size()});
    DrawRng rng{RandomSeed{5}};
    std::set<std::vector<TermValue>> drawn;
    for (int i = 0; i < 1000; ++i) {
      if (const auto value =
              DrawValues(terms, conditions, asked, kRoomy, rng)) {
        drawn.insert(*value);
      }
    }
    EXPECT_EQ(drawn, values);
    // Asked for nothing, a draw says whether the conditions can hold.
    EXPECT_EQ(
        DrawValues(terms, conditions, {}, kRoomy, rng).has_value(),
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
    EXPECT_EQ(LargestOfEach(terms, conditions, asked), largest);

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
    EXPECT_EQ(PossibleAmong(terms, conditions, candidates), possible);
    EXPECT_EQ(
        KeptAmong(terms, conditions, candidates),
        held.empty() ? std::nullopt : std::optional(kept));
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
  DrawRng rng{RandomSeed{6}};
  for (int i = 0; i < 20; ++i) {
    const auto drawn =
        DrawValues(terms, conditions, std::array{value}, kCramped, rng);
    ASSERT_TRUE(drawn.has_value());
    const TermValue& words = drawn->front();
    for (std::uint32_t part = 0; part < kParts; ++part) {
      const std::uint32_t first = part * kPart;
      const std::uint64_t bytes = words.at(first / 64) >> (first % 64);
      EXPECT_LT(((bytes & 0xFF) * ((bytes >> 8U) & 0xFF)) % 256, 4U);
    }
  }
}

}  // namespace
