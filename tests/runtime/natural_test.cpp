#include "lyra/runtime/natural.hpp"

#include <array>
#include <cstdint>
#include <gtest/gtest.h>
#include <span>
#include <vector>

#include "lyra/runtime/rng.hpp"

namespace {

using lyra::runtime::DrawRng;
using lyra::runtime::Natural;
using lyra::runtime::RandomSeed;

// The number one followed by `zeros` zero bits.
auto PowerOfTwo(std::uint32_t zeros) -> Natural {
  return Natural{1}.ShiftedLeft(zeros);
}

// Sums, differences and products carry and borrow across words: one less
// than 2^128, added to one, is 2^128; 2^128 less one is the first again; and
// (2^64 - 1)^2 is 2^128 - 2^65 + 1.
TEST(NaturalTest, ArithmeticCarriesAcrossWords) {
  const Natural all_ones = PowerOfTwo(128) - Natural{1};
  EXPECT_EQ(all_ones + Natural{1}, PowerOfTwo(128));
  EXPECT_EQ(PowerOfTwo(128) - Natural{1}, all_ones);
  const Natural word = Natural{~std::uint64_t{0}};
  EXPECT_EQ(word * word, PowerOfTwo(128) - PowerOfTwo(65) + Natural{1});
  EXPECT_EQ(Natural{} * word, Natural{});
  EXPECT_TRUE(PowerOfTwo(64) > word);
  EXPECT_TRUE(Natural{3} < Natural{5});
}

// A number is one number however it was come to, on both sides of where it
// outgrows a word: a sum, a product and a shift that just fit or just do not,
// and a difference and a taking of low bits that leave a word of a longer one.
TEST(NaturalTest, ANumberIsTheSameHoweverItWasComeTo) {
  constexpr std::uint64_t kGreatest = ~std::uint64_t{0};
  constexpr std::uint64_t kHalf = std::uint64_t{1} << 63U;
  const Natural greatest{kGreatest};
  const std::array<std::uint64_t, 2> past{0, 1};

  EXPECT_EQ(Natural{kHalf} + Natural{kHalf - 1}, greatest);
  EXPECT_EQ(Natural{kHalf} + Natural{kHalf}, Natural::FromWords(past));
  EXPECT_EQ(
      Natural{1U << 31U} * Natural{std::uint64_t{1} << 32U}, Natural{kHalf});
  EXPECT_EQ(
      Natural{std::uint64_t{1} << 32U} * Natural{std::uint64_t{1} << 32U},
      Natural::FromWords(past));
  EXPECT_EQ(Natural{1}.ShiftedLeft(63), Natural{kHalf});
  EXPECT_EQ(Natural{1}.ShiftedLeft(64), Natural::FromWords(past));
  EXPECT_EQ(
      Natural{3}.ShiftedLeft(63), Natural{kHalf} + Natural::FromWords(past));
  EXPECT_EQ(Natural{}.ShiftedLeft(200), Natural{});

  EXPECT_EQ(Natural::FromWords(past) - Natural{1}, greatest);
  EXPECT_EQ(Natural::FromWords(past) - Natural::FromWords(past), Natural{});
  Natural low = Natural::FromWords(past);
  EXPECT_EQ(low.TakeLowBits(1), std::vector<bool>{false});
  EXPECT_EQ(low, Natural{kHalf});

  EXPECT_TRUE(greatest < Natural::FromWords(past));
  EXPECT_EQ(greatest.BitLength(), 64U);
  EXPECT_EQ(Natural::FromWords(past).BitLength(), 65U);
  EXPECT_EQ(greatest.Words().size(), 1U);
  EXPECT_TRUE(Natural{0}.Words().empty());
}

// A draw below a bound of one word reaches every number below it and no other,
// the bound a power of two, one more than one, and one.
TEST(NaturalTest, ADrawBelowASmallBoundReachesEachNumber) {
  DrawRng rng{RandomSeed{5}};
  for (const std::uint64_t bound : {1U, 8U, 9U}) {
    std::vector<bool> reached(bound, false);
    for (int i = 0; i < 400; ++i) {
      const Natural drawn = Natural::DrawBelow(rng, Natural{bound});
      const std::uint64_t number = drawn.IsZero() ? 0 : drawn.Words().front();
      ASSERT_LT(number, bound);
      reached[number] = true;
    }
    EXPECT_EQ(reached, std::vector<bool>(bound, true));
  }
}

// Bits taken off the bottom come back least significant first and leave the
// rest shifted down, across a word boundary as within one.
TEST(NaturalTest, LowBitsComeOffAcrossAWord) {
  Natural n = PowerOfTwo(70) + Natural{0b101};
  const std::vector<bool> low = n.TakeLowBits(3);
  EXPECT_EQ(low, (std::vector<bool>{true, false, true}));
  EXPECT_EQ(n, PowerOfTwo(67));
  const std::vector<bool> more = n.TakeLowBits(68);
  EXPECT_TRUE(more[67]);
  EXPECT_TRUE(n.IsZero());
}

// Words above the highest one set are no part of the number.
TEST(NaturalTest, WordsClearAtTheTopMakeTheSameNumber) {
  const std::array<std::uint64_t, 3> words{5, 8, 0};
  EXPECT_EQ(Natural::FromWords(words), PowerOfTwo(67) + Natural{5});
  EXPECT_TRUE(Natural::FromWords(std::span(words).last(1)).IsZero());
}

// A draw below a bound past one word stays below it and reaches both halves
// of its range.
TEST(NaturalTest, ADrawBelowAWideBoundStaysBelowIt) {
  const Natural bound = PowerOfTwo(100) + Natural{7};
  const Natural half = PowerOfTwo(99);
  DrawRng rng{RandomSeed{11}};
  int high = 0;
  constexpr int kDraws = 2000;
  for (int i = 0; i < kDraws; ++i) {
    const Natural drawn = Natural::DrawBelow(rng, bound);
    ASSERT_TRUE(drawn < bound);
    high += drawn < half ? 0 : 1;
  }
  EXPECT_GT(high, 850);
  EXPECT_LT(high, 1150);
}

}  // namespace
