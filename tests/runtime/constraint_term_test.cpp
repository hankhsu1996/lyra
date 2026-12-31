#include "lyra/runtime/constraint_term.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <gtest/gtest.h>
#include <initializer_list>
#include <limits>
#include <span>
#include <string>
#include <tuple>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/simulation_error.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/runtime/constraint_bits.hpp"
#include "lyra/runtime/constraint_circuit.hpp"
#include "lyra/runtime/randomize_work.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/value_set.hpp"
#include "tests/base/written_at.hpp"

namespace {

using lyra::runtime::BinaryOperator;
using lyra::runtime::BitsOf;
using lyra::runtime::CircuitBits;
using lyra::runtime::CircuitFunction;
using lyra::runtime::ConstraintCircuit;
using lyra::runtime::ConstraintTerms;
using lyra::runtime::DrawBelow;
using lyra::runtime::DrawRng;
using lyra::runtime::LeafId;
using lyra::runtime::LeafTerms;
using lyra::runtime::NumberedTerms;
using lyra::runtime::RandomizeWork;
using lyra::runtime::RandomSeed;
using lyra::runtime::TermId;
using lyra::runtime::ValueRange;
using lyra::runtime::ValueSet;

constexpr std::array kSameWidth{
    BinaryOperator::kAdd,
    BinaryOperator::kSubtract,
    BinaryOperator::kMultiply,
    BinaryOperator::kDivide,
    BinaryOperator::kRemainder,
    BinaryOperator::kDivideSigned,
    BinaryOperator::kAnd,
    BinaryOperator::kRemainderSigned,
    BinaryOperator::kOr,
    BinaryOperator::kXor,
    BinaryOperator::kShiftLeft,
    BinaryOperator::kShiftRight,
    BinaryOperator::kShiftRightSigned};
constexpr std::array kComparisons{
    BinaryOperator::kEqual, BinaryOperator::kLess, BinaryOperator::kLessSigned};

auto BitOf(std::span<const std::uint64_t> words, std::size_t bit) -> bool {
  return ((words[bit / 64] >> (bit % 64)) & 1U) != 0;
}

// The bits of a value drawn so that the ends of a range, small numbers and
// values equal to each other come up as well as any other.
auto DrawValue(DrawRng& rng, std::uint32_t width) -> std::vector<bool> {
  std::vector<bool> bits(width, false);
  switch (DrawBelow(rng, 4)) {
    case 0:
      bits.assign(width, true);
      bits[DrawBelow(rng, width)] = false;
      break;
    case 1:
      bits[DrawBelow(rng, std::min(width, 9U))] = true;
      break;
    case 2:
      bits.back() = true;
      break;
    default:
      for (std::uint32_t i = 0; i < width; ++i) {
        bits[i] = DrawBelow(rng, 2) != 0;
      }
  }
  return bits;
}

auto WordsOf(const std::vector<bool>& bits) -> std::vector<std::uint64_t> {
  std::vector<std::uint64_t> words((bits.size() + 63) / 64, 0);
  for (std::size_t i = 0; i < bits.size(); ++i) {
    words[i / 64] |= std::uint64_t{bits[i]} << (i % 64);
  }
  return words;
}

// Every operation has one value whichever way it is worked out: over the words
// of values already held, and over the bits a solver is given, at widths below,
// at and past a word. The bits are made from the terms as numbered by
// themselves.
TEST(ConstraintTermTest, WordsAndBitsAgreeOnEveryOperation) {
  DrawRng rng{RandomSeed{21}};
  for (const std::uint32_t width : {1U, 2U, 7U, 63U, 64U, 65U, 130U}) {
    SCOPED_TRACE("width " + std::to_string(width));
    ConstraintTerms terms;
    const TermId a = terms.TermOf(terms.Leaf(width));
    const TermId b = terms.TermOf(terms.Leaf(width));
    const TermId size = terms.TermOf(terms.Leaf(32));
    std::vector<TermId> made;
    for (const BinaryOperator op : kSameWidth) {
      made.push_back(terms.Binary(op, a, b));
      // An operation over what others make rather than over a value.
      made.push_back(terms.Binary(op, terms.Not(b), terms.Negate(a)));
    }
    // A shift by an amount of another width.
    made.push_back(terms.Binary(BinaryOperator::kShiftLeft, a, size));
    made.push_back(terms.Binary(BinaryOperator::kShiftRightSigned, a, size));
    std::vector<TermId> truths;
    for (const BinaryOperator op : kComparisons) {
      truths.push_back(terms.Binary(op, a, b));
    }
    truths.push_back(terms.AnyBit(a));
    truths.push_back(terms.HoldsPosition(size, 5));
    truths.push_back(terms.AllDifferent(std::array{a, b}));
    truths.push_back(
        terms.AllDifferent(std::array{a, terms.Number(1, width), b}));
    truths.push_back(terms.AllDifferent(
        std::array{terms.Binary(BinaryOperator::kAnd, a, b), a, b}));
    if (width <= 64) {
      const std::uint64_t greatest = ~std::uint64_t{0} >> (64 - width);
      truths.push_back(terms.IsAmong(
          a, ValueSet(
                 {{.low = 0, .high = greatest / 7},
                  {.low = greatest / 2, .high = greatest / 2},
                  {.low = greatest / 4 * 3, .high = greatest - 1}})));
      truths.push_back(terms.IsAmong(b, ValueSet{}));
      truths.push_back(terms.IsAmong(b, ValueSet::All(width)));
    }
    made.push_back(terms.And(truths[0], truths[1]));
    made.push_back(terms.Or(truths[2], terms.Not(truths[3])));
    made.push_back(terms.Select(truths[1], a, b));
    made.push_back(terms.SignExtend(a, width + 67));
    made.push_back(terms.ZeroExtend(b, width + 3));
    const TermId joined = terms.Join(std::array{a, size, b});
    made.push_back(joined);
    made.push_back(terms.Slice(joined, width / 2, width + 1));
    made.push_back(
        terms.Slice(terms.Binary(BinaryOperator::kAdd, a, b), width / 3, 1));
    made.insert(made.end(), truths.begin(), truths.end());

    const NumberedTerms numbered = terms.Numbered(made);
    ConstraintCircuit circuit;
    RandomizeWork work({}, std::numeric_limits<std::size_t>::max());
    const std::vector<CircuitBits> bits = BitsOf(numbered.list, circuit, work);
    CircuitBits every_bit;
    for (const TermId root : numbered.roots) {
      const CircuitBits& of = bits[root.at];
      every_bit.insert(every_bit.end(), of.begin(), of.end());
    }

    // A narrow value meets more of its values in as many gates.
    const int rounds = width < 8 ? 400 : 8;
    for (int round = 0; round < rounds; ++round) {
      const std::array values{
          DrawValue(rng, width), DrawValue(rng, width), DrawValue(rng, 32)};
      LeafTerms held;
      const std::array leaves{a, b, size};
      std::vector<bool> inputs;
      // The first operation reads `a`, then `b`; the size comes after both.
      for (std::uint32_t i = 0; i < leaves.size(); ++i) {
        held.emplace(
            LeafId{i},
            terms.Constant(WordsOf(values.at(i)), terms.WidthOf(leaves.at(i))));
        inputs.insert(inputs.end(), values.at(i).begin(), values.at(i).end());
      }
      std::vector<TermId> settled = made;
      std::vector<TermId*> places;
      for (TermId& term : settled) {
        places.push_back(&term);
      }
      terms.Substitute(places, held);
      const std::vector<bool> expected =
          CircuitFunction(circuit, every_bit).At(inputs);
      std::size_t next = 0;
      for (std::size_t i = 0; i < made.size(); ++i) {
        const auto words = terms.ConstantOf(settled[i]);
        ASSERT_TRUE(words.has_value()) << "term " << i;
        for (std::size_t bit = 0; bit < terms.WidthOf(settled[i]); ++bit) {
          ASSERT_EQ(BitOf(*words, bit), expected.at(next++))
              << "term " << i << " bit " << bit;
        }
      }
      ASSERT_EQ(next, expected.size());
    }
  }
}

// A circuit stops being made once the work it costs is gone, within one term
// that many pairs of values make as well as between terms.
TEST(ConstraintTermTest, BitsPastWhatMayBeSpentAreNotMade) {
  constexpr std::size_t kLimit = 100'000;
  ConstraintTerms terms;
  std::vector<TermId> values;
  for (int i = 0; i < 500; ++i) {
    values.push_back(terms.TermOf(terms.Leaf(64)));
  }
  const NumberedTerms numbered =
      terms.Numbered(std::vector{terms.AllDifferent(values)});
  ConstraintCircuit circuit;
  RandomizeWork work({}, kLimit);
  const lyra::base::SourceLocationScope written(lyra::test::kWrittenAt);
  EXPECT_THROW(
      static_cast<void>(BitsOf(numbered.list, circuit, work)),
      lyra::SimulationError);
  EXPECT_LT(circuit.CostOfMaking(), 2 * kLimit);
}

// A term over a value nothing holds is no constant whatever arithmetic says of
// it, while a held operand that decides `&&`, `||` or `?:` does decide it (LRM
// 18.5.12, Figure 18-3; LRM 11.4.11).
TEST(ConstraintTermTest, OnlyWhatTheTextDecidesIsHeld) {
  ConstraintTerms terms;
  const TermId x = terms.TermOf(terms.Leaf(8));
  const TermId zero = terms.Number(0, 8);
  const TermId open = terms.AnyBit(x);
  EXPECT_FALSE(terms.ConstantOf(terms.Binary(BinaryOperator::kAnd, x, zero)));
  EXPECT_FALSE(terms.ConstantOf(terms.Binary(BinaryOperator::kXor, x, x)));
  EXPECT_FALSE(terms.ConstantOf(terms.Equal(x, x)));
  EXPECT_FALSE(terms.ConstantOf(terms.Binary(BinaryOperator::kLess, x, zero)));
  EXPECT_TRUE(terms.IsHeld(terms.And(open, terms.Bool(false)), false));
  EXPECT_TRUE(terms.IsHeld(terms.And(terms.Bool(false), open), false));
  EXPECT_TRUE(terms.IsHeld(terms.Or(open, terms.Bool(true)), true));
  EXPECT_TRUE(terms.IsHeld(terms.Or(terms.Bool(true), open), true));
  EXPECT_EQ(terms.And(open, terms.Bool(true)), open);
  EXPECT_EQ(terms.Or(terms.Bool(false), open), open);
  EXPECT_EQ(terms.Select(terms.Bool(true), x, zero), x);
  EXPECT_EQ(terms.Select(terms.Bool(false), x, zero), zero);
}

// One operation over the same operands is one term, and a part of joined
// values reads only those it lies in.
TEST(ConstraintTermTest, TheSameStatementIsOneTerm) {
  ConstraintTerms terms;
  const TermId x = terms.TermOf(terms.Leaf(8));
  const TermId y = terms.TermOf(terms.Leaf(8));
  std::vector<TermId> sums;
  // Enough others in between that where terms are looked up has grown.
  for (std::uint64_t i = 0; i < 1000; ++i) {
    sums.push_back(
        terms.Binary(BinaryOperator::kAdd, x, terms.Number(i % 256, 8)));
    EXPECT_EQ(sums[i], sums[i % 256]);
  }
  const TermId pair = terms.Concatenate(x, y);
  EXPECT_EQ(terms.Slice(pair, 0, 8), y);
  EXPECT_EQ(terms.Slice(pair, 8, 8), x);
  EXPECT_EQ(terms.Slice(terms.Slice(pair, 2, 12), 7, 3), terms.Slice(x, 1, 3));
  EXPECT_EQ(
      terms.LeavesRead(std::array{terms.Slice(pair, 9, 2)}),
      std::vector{LeafId{0}});
}

// However its ranges are ordered, repeated or overlap, a set is the same ranges
// in increasing order, up to the greatest number a word holds.
TEST(ConstraintTermTest, ASetOfValuesIsItsLeastRanges) {
  constexpr std::uint64_t kGreatest = std::numeric_limits<std::uint64_t>::max();
  const ValueSet set(
      {{.low = kGreatest, .high = kGreatest},
       {.low = 5, .high = 6},
       {.low = 7, .high = 7},
       {.low = 6, .high = 6},
       {.low = 1, .high = 2},
       {.low = 2, .high = 3},
       {.low = 12, .high = 20},
       {.low = 11, .high = 11},
       {.low = 13, .high = 14},
       {.low = kGreatest - 1, .high = kGreatest},
       {.low = kGreatest, .high = kGreatest}});
  const std::vector<ValueRange> least{
      {.low = 1, .high = 3},
      {.low = 5, .high = 7},
      {.low = 11, .high = 20},
      {.low = kGreatest - 1, .high = kGreatest}};
  EXPECT_TRUE(std::ranges::equal(set.Ranges(), least));

  std::vector<ValueRange> added;
  for (const std::uint64_t number :
       {kGreatest - 1, kGreatest, std::uint64_t{0}, std::uint64_t{1},
        std::uint64_t{1}, std::uint64_t{7}, std::uint64_t{5},
        std::uint64_t{6}}) {
    AddNumber(added, number);
  }
  const std::vector<ValueRange> runs{
      {.low = kGreatest - 1, .high = kGreatest},
      {.low = 0, .high = 1},
      {.low = 1, .high = 1},
      {.low = 7, .high = 7},
      {.low = 5, .high = 6}};
  EXPECT_EQ(added, runs);
}

// A run of ORs comparing a value with numbers is one term, wherever the run
// stands and in whatever order it names them; what else the run holds stays
// beside it.
TEST(ConstraintTermTest, ARunOfComparisonsIsOneTerm) {
  for (const std::uint32_t width : {8U, 64U}) {
    SCOPED_TRACE("width " + std::to_string(width));
    ConstraintTerms terms;
    const TermId x = terms.TermOf(terms.Leaf(width));
    const TermId y = terms.TermOf(terms.Leaf(width));
    const TermId other = terms.TermOf(terms.Leaf(1));
    const auto is = [&](TermId of, std::uint64_t number) {
      return terms.Equal(of, terms.Number(number, width));
    };
    const TermId among = terms.IsAmong(
        x, ValueSet({{.low = 2, .high = 4}, {.low = 9, .high = 9}}));
    EXPECT_EQ(
        terms.IsAmong(
            x, ValueSet({{.low = 9, .high = 9}, {.low = 2, .high = 4}})),
        among);
    TermId run = terms.Or(terms.Or(is(x, 9), is(x, 3)), is(x, 4));
    run = terms.Or(run, terms.Equal(terms.Number(2, width), x));
    EXPECT_EQ(terms.ComparisonsGathered(run), among);
    EXPECT_EQ(terms.ComparisonsGathered(terms.Not(run)), terms.Not(among));
    // Some numbers asked about at once, beside others.
    EXPECT_EQ(
        terms.ComparisonsGathered(terms.Or(
            terms.IsAmong(x, ValueSet::Of({.low = 2, .high = 3})),
            terms.Or(
                is(x, 9),
                terms.IsAmong(x, ValueSet::Of({.low = 3, .high = 4}))))),
        among);
    EXPECT_EQ(
        terms.ComparisonsGathered(
            terms.Or(run, terms.Or(other, terms.IsAmong(y, ValueSet{})))),
        terms.Or(terms.Or(among, other), terms.IsAmong(y, ValueSet{})));
    EXPECT_EQ(
        terms.ComparisonsGathered(terms.And(other, run)),
        terms.And(other, among));
    // Over single bits, joining bit by bit is the same operation.
    EXPECT_EQ(
        terms.Binary(BinaryOperator::kOr, other, among),
        terms.Or(other, among));
    EXPECT_EQ(
        terms.Binary(BinaryOperator::kAnd, other, among),
        terms.And(other, among));
    // A held bit decides only a logical operation (LRM 18.5.12).
    EXPECT_FALSE(terms.IsHeld(
        terms.Binary(BinaryOperator::kAnd, other, terms.Bool(false)), false));
    EXPECT_FALSE(terms.IsHeld(
        terms.Binary(BinaryOperator::kOr, terms.Bool(true), other), true));
    // Two values and a condition of another kind, taken in turn.
    TermId mixed = other;
    for (const std::uint64_t number : {9, 2, 3, 4}) {
      mixed = terms.Or(mixed, terms.Or(is(x, number), is(y, number)));
    }
    EXPECT_EQ(
        terms.ComparisonsGathered(mixed),
        terms.Or(
            terms.Or(other, among),
            terms.IsAmong(
                y, ValueSet({{.low = 2, .high = 4}, {.low = 9, .high = 9}}))));
    // One number is a comparison, however often it is named.
    EXPECT_EQ(
        terms.ComparisonsGathered(terms.Or(is(x, 7), other)),
        terms.Or(is(x, 7), other));
    EXPECT_EQ(terms.IsAmong(x, ValueSet::Of(7)), is(x, 7));
  }
  // A number of more than a word is compared by itself.
  ConstraintTerms terms;
  const TermId wide = terms.TermOf(terms.Leaf(65));
  const TermId run = terms.Or(
      terms.Equal(wide, terms.Number(1, 65)),
      terms.Equal(wide, terms.Number(2, 65)));
  EXPECT_EQ(terms.ComparisonsGathered(run), run);
}

// Whether a value is one of some numbers reads the value until it is held,
// even where every number or none is among them (LRM 18.5.12).
TEST(ConstraintTermTest, OneOfSomeNumbersIsHeldWhereTheValueIs) {
  ConstraintTerms terms;
  const LeafId leaf = terms.Leaf(8);
  const TermId x = terms.TermOf(leaf);
  for (const ValueSet& numbers :
       {ValueSet::All(8), ValueSet{}, ValueSet::Of({.low = 3, .high = 5})}) {
    TermId among = terms.IsAmong(x, numbers);
    EXPECT_FALSE(terms.ConstantOf(among).has_value());
    EXPECT_EQ(terms.LeavesRead(std::array{among}), std::vector{leaf});
    const std::array places{&among};
    terms.Substitute(places, LeafTerms{{leaf, terms.Number(5, 8)}});
    EXPECT_TRUE(terms.IsHeld(among, numbers.Contains(5)));
  }
  // Numberings differ where the numbers do.
  const auto numbered = [&](std::uint64_t high) {
    return terms.Numbered(
        std::array{terms.IsAmong(x, ValueSet::Of({.low = 3, .high = high}))});
  };
  EXPECT_EQ(numbered(5), numbered(5));
  EXPECT_NE(numbered(5), numbered(6));
  EXPECT_NE(
      NumberedTerms::Hash{}(numbered(5)), NumberedTerms::Hash{}(numbered(6)));
  // The terms of a numbering are the ones it lists.
  ConstraintTerms again(numbered(6).list);
  EXPECT_EQ(
      again.IsAmong(
          again.TermOf(LeafId{0}), ValueSet::Of({.low = 3, .high = 6})),
      numbered(6).roots.front());
}

// That values all differ is one statement over all of them, held where two of
// them are held as the same number and where every one is held.
TEST(ConstraintTermTest, ThatValuesAllDifferIsOneStatement) {
  constexpr std::uint32_t kWidth = 8;
  ConstraintTerms terms;
  const auto number = [&](std::uint64_t value) {
    return terms.Number(value, kWidth);
  };
  const std::array leaves{
      terms.Leaf(kWidth), terms.Leaf(kWidth), terms.Leaf(kWidth)};
  std::array<TermId, 3> x{};
  std::ranges::transform(
      leaves, x.begin(), [&](LeafId leaf) { return terms.TermOf(leaf); });
  const std::size_t before = terms.Size();
  const TermId differ = terms.AllDifferent(x);
  EXPECT_EQ(terms.Size(), before + 1);
  EXPECT_EQ(terms.AllDifferent(x), differ);
  EXPECT_EQ(
      terms.LeavesRead(std::array{differ}),
      std::vector(leaves.begin(), leaves.end()));

  // Fewer than two have nothing to differ from.
  EXPECT_TRUE(terms.IsHeld(terms.AllDifferent({}), true));
  EXPECT_TRUE(terms.IsHeld(terms.AllDifferent(std::array{x[0]}), true));
  // Two that differ are two that are not equal.
  EXPECT_EQ(
      terms.AllDifferent(std::array{x[0], x[1]}),
      terms.Not(terms.Equal(x[0], x[1])));

  const auto with = [&](std::initializer_list<std::uint64_t> held) {
    LeafTerms by;
    std::size_t at = 0;
    for (const std::uint64_t value : held) {
      by.emplace(leaves.at(at++), number(value));
    }
    TermId out = differ;
    const std::array places{&out};
    terms.Substitute(places, by);
    return out;
  };
  EXPECT_FALSE(terms.ConstantOf(with({4})).has_value());
  EXPECT_FALSE(terms.ConstantOf(with({4, 5})).has_value());
  EXPECT_TRUE(terms.IsHeld(with({4, 4}), false));
  EXPECT_TRUE(terms.IsHeld(with({4, 5, 6}), true));
  EXPECT_TRUE(terms.IsHeld(with({4, 5, 4}), false));

  // The terms of a numbering are the ones it lists, and numberings differ
  // where the values named do.
  const NumberedTerms numbered = terms.Numbered(std::array{differ});
  ConstraintTerms again(numbered.list);
  EXPECT_EQ(
      again.AllDifferent(
          std::array{
              again.TermOf(LeafId{0}), again.TermOf(LeafId{1}),
              again.TermOf(LeafId{2})}),
      numbered.roots.front());
  const NumberedTerms of_five = terms.Numbered(std::array{with({5})});
  const NumberedTerms of_six = terms.Numbered(std::array{with({6})});
  EXPECT_NE(of_five, of_six);
  EXPECT_NE(NumberedTerms::Hash{}(of_five), NumberedTerms::Hash{}(of_six));
}

// Two statements alike are numbered alike, whatever else is stated around each
// of them, and unlike ones are not.
TEST(ConstraintTermTest, ANumberingIsOfTheStatementAlone) {
  const auto less = [](std::size_t others, std::uint64_t bound) {
    ConstraintTerms terms;
    TermId around = terms.Bool(true);
    for (std::size_t i = 0; i < others; ++i) {
      around = terms.And(
          around,
          terms.Equal(terms.TermOf(terms.Leaf(16)), terms.Number(i, 16)));
    }
    EXPECT_EQ(terms.LeavesRead(std::array{around}).size(), others);
    const TermId x = terms.TermOf(terms.Leaf(8));
    return terms.Numbered(
        std::array{
            terms.Binary(BinaryOperator::kLess, x, terms.Number(bound, 8))});
  };
  EXPECT_EQ(less(0, 5), less(7, 5));
  EXPECT_EQ(
      NumberedTerms::Hash{}(less(0, 5)), NumberedTerms::Hash{}(less(7, 5)));
  EXPECT_NE(less(0, 5), less(0, 6));
}

// Every operator but a shift and a concatenation reads operands of one width,
// which whoever states the constraint has extended them to (LRM 11.8.2).
TEST(ConstraintTermTest, OperandsOfTwoWidthsAreRefused) {
  ConstraintTerms terms;
  const TermId narrow = terms.TermOf(terms.Leaf(8));
  const TermId wide = terms.TermOf(terms.Leaf(16));
  for (const BinaryOperator op :
       {BinaryOperator::kAdd, BinaryOperator::kAnd, BinaryOperator::kEqual,
        BinaryOperator::kLessSigned}) {
    EXPECT_THROW(
        std::ignore = terms.Binary(op, narrow, wide), lyra::InternalError);
  }
  EXPECT_THROW(
      std::ignore = terms.Select(terms.AnyBit(wide), narrow, wide),
      lyra::InternalError);
  EXPECT_EQ(
      terms.WidthOf(terms.Binary(BinaryOperator::kShiftLeft, wide, narrow)),
      16U);
  EXPECT_EQ(terms.WidthOf(terms.Concatenate(wide, narrow)), 24U);
}

// An array's size read only for whether it holds an element is not named by
// the text that reads the element (LRM 18.4).
TEST(ConstraintTermTest, AnElementReadDoesNotNameTheSize) {
  ConstraintTerms terms;
  const TermId size = terms.TermOf(terms.Leaf(32));
  const TermId element = terms.TermOf(terms.Leaf(8));
  const TermId read =
      terms.And(terms.HoldsPosition(size, 3), terms.AnyBit(element));
  EXPECT_EQ(
      terms.LeavesRead(std::array{read}), (std::vector{LeafId{0}, LeafId{1}}));
  EXPECT_EQ(terms.LeavesNamed(std::array{read}), std::vector{LeafId{1}});
  EXPECT_EQ(
      terms.LeavesNamed(std::array{read, terms.AnyBit(size)}),
      (std::vector{LeafId{0}, LeafId{1}}));
}

}  // namespace
