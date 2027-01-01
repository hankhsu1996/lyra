#include "lyra/runtime/exact_chance.hpp"

#include <array>
#include <cmath>
#include <cstddef>
#include <cstdint>
#include <gtest/gtest.h>
#include <optional>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/rng.hpp"
#include "tests/framework/chi_squared.hpp"

namespace {

using lyra::InternalError;
using lyra::runtime::DrawPart;
using lyra::runtime::DrawRng;
using lyra::runtime::ExactChance;
using lyra::runtime::IsBelow;
using lyra::runtime::Natural;
using lyra::runtime::RandomSeed;
using lyra::test::Cell;
using lyra::test::ChiSquaredDeviate;

using Words = std::vector<std::uint64_t>;

// The first bits of a third, and any 64 after them.
constexpr std::uint64_t kThird = 0x5555'5555'5555'5555;

// Whether words that start like a third are below it is told as soon as one of
// them is unlike it, and never before.
template <class IsBelowThird>
void ExpectToldLikeAThird(const IsBelowThird& is_below) {
  EXPECT_EQ(is_below(Words{kThird - 1}), true);
  EXPECT_EQ(is_below(Words{kThird + 1}), false);
  EXPECT_EQ(is_below(Words{kThird}), std::nullopt);
  EXPECT_EQ(is_below(Words{kThird, kThird}), std::nullopt);
  EXPECT_EQ(is_below(Words{kThird, kThird - 1}), true);
  EXPECT_EQ(is_below(Words{kThird, kThird + 1}), false);
}

TEST(ExactChanceTest, AnEndIsToldFromTheBitsOfARealNumberExactly) {
  ExpectToldLikeAThird([](const Words& words) { return IsBelow(words, 3, 1); });
  ExpectToldLikeAThird(
      [](const Words& words) { return IsBelow(words, 0x3p-900, 0x1p-900); });
  const Words half{std::uint64_t{1} << 63U};
  EXPECT_EQ(IsBelow(half, 1, 0.5), false);
  EXPECT_EQ(IsBelow(Words{half.front() - 1}, 1, 0.5), true);
}

// Whatever a chance is put together from, numbers of any size and far above and
// below one, it is the product of them and nothing is rounded.
TEST(ExactChanceTest, AChanceIsExactlyWhatItIsMadeOf) {
  ExactChance third;
  third.Times(std::uint64_t{5});
  third.Times(0x1.8p-700);
  third.Times(Natural{7}.ShiftedLeft(210));
  third.DivideBy(35);
  third.DivideByDistance(0x1.8p-500, 0x3p-499);
  third.MultiplyByPowerOfTwo(-10);
  ExpectToldLikeAThird(
      [&](const Words& words) { return third.IsAbove(words); });
}

TEST(ExactChanceTest, AChanceComesOutAsOftenAsItSays) {
  constexpr std::size_t kDraws = 200'000;
  DrawRng rng{RandomSeed{5}};
  // Of numbers whose rounding goes either way, many of them.
  ExactChance chance;
  for (const std::uint64_t by : {3U, 7U, 11U, 13U, 17U, 19U}) {
    chance.DivideBy(by);
    chance.Times(static_cast<double>(by));
  }
  chance.Times(std::uint64_t{3});
  chance.DivideBy(7);
  ExactChance always;
  always.Times(std::uint64_t{3});
  always.DivideByDistance(1, 4);
  double seen = 0;
  for (std::size_t i = 0; i < kDraws; ++i) {
    seen += chance.Happens(rng) ? 1 : 0;
    ASSERT_TRUE(always.Happens(rng));
  }
  constexpr double kChance = 3.0 / 7.0;
  const std::array cells{
      Cell{.expected = kDraws * kChance, .seen = seen},
      Cell{.expected = kDraws * (1 - kChance), .seen = kDraws - seen}};
  EXPECT_LT(ChiSquaredDeviate(cells), 5);
}

TEST(ExactChanceTest, AChanceAboveOneIsAnError) {
  DrawRng rng{RandomSeed{6}};
  ExactChance chance;
  chance.Times(std::uint64_t{8});
  chance.DivideBy(7);
  const auto draw = [&] { return chance.Happens(rng); };
  const auto compare = [&] { return chance.IsAbove(Words{0}); };
  EXPECT_THROW(draw(), InternalError);
  EXPECT_THROW(compare(), InternalError);
}

// A part is drawn as often as it is long, and one of no length never.
TEST(ExactChanceTest, APartIsDrawnAsOftenAsItIsLong) {
  constexpr std::size_t kDraws = 200'000;
  constexpr std::array<double, 6> kEnds{0, 1, 4, 4, 4.5, 7};
  std::array<Cell, 4> cells{};
  constexpr std::array<std::size_t, 6> kCellOf{4, 0, 1, 4, 2, 3};
  for (std::size_t i = 1; i < kEnds.size(); ++i) {
    if (kCellOf.at(i) < cells.size()) {
      cells.at(kCellOf.at(i)).expected =
          kDraws * (kEnds.at(i) - kEnds.at(i - 1)) / kEnds.back();
    }
  }
  DrawRng rng{RandomSeed{7}};
  for (std::size_t i = 0; i < kDraws; ++i) {
    const std::size_t part = DrawPart(
        rng, kEnds.size(), [&](std::size_t at) { return kEnds.at(at); });
    ASSERT_LT(kCellOf.at(part), cells.size()) << part;
    cells.at(kCellOf.at(part)).seen += 1;
  }
  EXPECT_LT(ChiSquaredDeviate(cells), 5);
}

}  // namespace
