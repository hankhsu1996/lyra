#include "lyra/runtime/constraint_term.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <gtest/gtest.h>
#include <span>
#include <string>
#include <tuple>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/runtime/constraint_bits.hpp"
#include "lyra/runtime/constraint_circuit.hpp"
#include "lyra/runtime/rng.hpp"

namespace {

using lyra::runtime::BinaryOperator;
using lyra::runtime::BitsOf;
using lyra::runtime::CircuitBits;
using lyra::runtime::ConstraintCircuit;
using lyra::runtime::ConstraintTerms;
using lyra::runtime::DrawBelow;
using lyra::runtime::DrawRng;
using lyra::runtime::LeafId;
using lyra::runtime::LeafTerms;
using lyra::runtime::NumberedTerms;
using lyra::runtime::RandomSeed;
using lyra::runtime::TermId;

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
    const std::vector<CircuitBits> bits = BitsOf(numbered.list, circuit);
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
      const std::vector<bool> expected = circuit.Evaluate(every_bit, inputs);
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
