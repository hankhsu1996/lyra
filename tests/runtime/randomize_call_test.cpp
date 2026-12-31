#include "lyra/runtime/randomize_call.hpp"

#include <array>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <gtest/gtest.h>
#include <limits>
#include <optional>
#include <set>
#include <tuple>
#include <type_traits>
#include <utility>
#include <vector>

#include "lyra/base/simulation_error.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/runtime/constraint_cycle.hpp"
#include "lyra/runtime/constraint_problem.hpp"
#include "lyra/runtime/randomization.hpp"
#include "lyra/runtime/randomize_descriptions.hpp"
#include "lyra/runtime/randomize_text.hpp"
#include "lyra/runtime/randomize_work.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/runtime.hpp"
#include "lyra/runtime/var.hpp"
#include "lyra/support/random_qualifier.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/integral_value_type.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/object_ref.hpp"
#include "lyra/value/value_type.hpp"
#include "tests/base/written_at.hpp"

namespace {

using lyra::test::kWrittenAt;

using lyra::runtime::BitRun;
using lyra::runtime::ConstraintProblem;
using lyra::runtime::DrawRng;
using lyra::runtime::ErasedReference;
using lyra::runtime::Place;
using lyra::runtime::RandomizeCall;
using lyra::runtime::RandomizeWork;
using lyra::runtime::RandomPart;
using lyra::runtime::RandomSeed;
using lyra::runtime::RandomVariablePath;
using lyra::runtime::StatedTexts;
using lyra::runtime::TellChosenBits;
using lyra::runtime::TellHeld;
using lyra::runtime::TellUniqueMember;
using lyra::runtime::TellUniqueRequire;
using lyra::runtime::TellUniqueSet;
using lyra::runtime::TellVariable;
using lyra::runtime::Told;
using lyra::value::BitVector;
using lyra::value::IntegralValueType;

constexpr auto kRand = lyra::support::RandomQualifier::kRand;

// The run the calls are made in, at the budget a run has by default.
auto TheRun() -> lyra::runtime::Runtime& {
  static lyra::runtime::Runtime run;
  return run;
}

// Whether what is stated of the call has an answer, with no step to take first.
auto Answers(RandomizeCall& problem) -> bool {
  return !problem.NextStep() && !problem.Failed();
}

template <typename T>
auto TypeOf() -> const lyra::value::ValueType& {
  return IntegralValueType::Of<T>().Type();
}

template <typename T>
auto Lent(T& storage) -> ErasedReference {
  return ErasedReference{.holder = {}, .storage = &storage};
}

// The part naming the whole of the variable `storage`, which one owner keeps
// the modes of.
template <typename T>
auto PartOf(T& storage) -> RandomPart {
  static lyra::runtime::RandomizationModes modes;
  return RandomPart{
      .owner = &modes,
      .path = RandomVariablePath{
          .declared = std::bit_cast<std::uintptr_t>(&storage), .steps = {}}};
}

// The term of `storage` once it is declared as `declared` says, as a
// constraint naming it reads it.
template <typename T>
auto TermOf(
    RandomizeCall& problem, T& storage, lyra::support::RandomQualifier declared,
    lyra::runtime::ConstraintCycle* cycle = nullptr) -> std::int64_t {
  problem.Declare(
      Lent(storage), PartOf(storage), &storage, TypeOf<T>(),
      problem.Chosen(declared, true, false), cycle, nullptr);
  return problem.Named(Lent(storage), &storage, TypeOf<T>());
}

// The primary naming every bit of the variable `storage` is, and the one
// naming `count` bits of it from bit `first`.
template <typename T>
auto Whole(RandomizeCall& problem, T& storage) -> std::int64_t {
  return problem.PrimaryBits(
      0, static_cast<std::int64_t>(T::kWidth), Lent(storage), Lent(storage));
}
template <typename T>
auto Bits(
    RandomizeCall& problem, T& storage, std::int64_t first, std::int64_t count)
    -> std::int64_t {
  return problem.PrimaryBits(first, count, Lent(storage), Lent(storage));
}

// The bit of `storage` reached at `position`, which holds zero where the call
// does not choose it, and places the bit where the call does.
template <class T>
auto BitAt(RandomizeCall& problem, T& storage, std::int64_t position)
    -> std::int64_t {
  const std::int64_t bit = Bits(problem, storage, 0, 1);
  if (!problem.Chooses(position)) {
    return bit;
  }
  const std::int64_t placed = problem.PrimaryPlacedBy(position);
  problem.PrimaryMayBe(placed, bit);
  return placed;
}

// `width` bits of the term `a` from bit `first` up.
auto BitsFrom(
    RandomizeCall& problem, std::int64_t a, std::int64_t first,
    std::int64_t width) -> std::int64_t {
  const auto position = BitVector<64>::FromInt(first);
  return problem.Slice(
      a, problem.Constant(&position, TypeOf<BitVector<64>>()), width);
}

// The guard of a constraint under no condition.
auto Always(RandomizeCall& problem) -> std::int64_t {
  BitVector<1> on = BitVector<1>::FromInt(1);
  return problem.Constant(&on, TypeOf<BitVector<1>>());
}

// LRM 18.6.1: an answer lands in every variable chosen and makes every
// constraint true; a variable held reads as the constant it holds.
TEST(RandomizeCallTest, AnAnswerMeetsEveryConstraintAndLands) {
  DrawRng rng{RandomSeed{3}};
  for (int round = 0; round < 200; ++round) {
    BitVector<8> x = BitVector<8>::FromInt(0);
    BitVector<8> y = BitVector<8>::FromInt(0);
    BitVector<8> held = BitVector<8>::FromInt(40);
    RandomizeCall problem(
        TheRun(), rng, lyra::value::ObjectRef{}, false, kWrittenAt);
    const std::int64_t tx = TermOf(problem, x, kRand);
    const std::int64_t ty = TermOf(problem, y, kRand);
    const std::int64_t th =
        problem.Named(Lent(held), &held, TypeOf<BitVector<8>>());
    // x < y, and x + y == held.
    problem.Require(problem.Less(tx, ty, false));
    problem.Require(problem.Equal(problem.Add(tx, ty), th));
    ASSERT_TRUE(Answers(problem));
    problem.Commit();
    EXPECT_LT(x.ToInt64(), y.ToInt64());
    EXPECT_EQ((x.ToInt64() + y.ToInt64()) % 256, 40);
    EXPECT_EQ(held.ToInt64(), 40);
  }
}

// LRM 18.6.3: where nothing meets the constraints, randomize() fails and every
// variable keeps what it held.
TEST(RandomizeCallTest, AnInfeasibleProblemChangesNothing) {
  DrawRng rng{RandomSeed{4}};
  BitVector<8> x = BitVector<8>::FromInt(17);
  RandomizeCall problem(
      TheRun(), rng, lyra::value::ObjectRef{}, false, kWrittenAt);
  const std::int64_t tx = TermOf(problem, x, kRand);
  BitVector<8> five = BitVector<8>::FromInt(5);
  const std::int64_t t5 = problem.Constant(&five, TypeOf<BitVector<8>>());
  problem.Require(problem.Less(tx, t5, false));
  problem.Require(problem.Less(t5, tx, false));
  EXPECT_FALSE(Answers(problem));
  EXPECT_EQ(x.ToInt64(), 17);
}

// LRM 18.14: what one call draws does not move what the object's next call
// draws. A call that draws one easy value and one that draws many leave the
// generator they were handed in the same state.
TEST(RandomizeCallTest, ACallAdvancesTheGeneratorTheSameWhateverItDraws) {
  DrawRng easy_rng{RandomSeed{30}};
  DrawRng hard_rng{RandomSeed{30}};
  {
    BitVector<8> x = BitVector<8>::FromInt(0);
    BitVector<8> two = BitVector<8>::FromInt(2);
    RandomizeCall problem(
        TheRun(), easy_rng, lyra::value::ObjectRef{}, false, kWrittenAt);
    const std::int64_t tx = TermOf(problem, x, kRand);
    problem.Require(problem.Less(
        tx, problem.Constant(&two, TypeOf<BitVector<8>>()), false));
    ASSERT_TRUE(Answers(problem));
  }
  {
    BitVector<32> a = BitVector<32>::FromInt(0);
    BitVector<32> b = BitVector<32>::FromInt(0);
    BitVector<32> c = BitVector<32>::FromInt(0);
    RandomizeCall problem(
        TheRun(), hard_rng, lyra::value::ObjectRef{}, false, kWrittenAt);
    const std::int64_t ta = TermOf(problem, a, kRand);
    const std::int64_t tb = TermOf(problem, b, kRand);
    const std::int64_t tc = TermOf(problem, c, kRand);
    problem.Require(problem.Less(ta, tb, false));
    problem.Require(problem.Less(tb, tc, false));
    ASSERT_TRUE(Answers(problem));
  }
  EXPECT_EQ(easy_rng.StateText(), hard_rng.StateText());
}

// A run whose node budget is four, which no condition below fits whole.
auto ARunOfFourNodes() -> lyra::runtime::Runtime& {
  static lyra::runtime::Runtime run{lyra::runtime::RuntimeOptions{
      .command_line = {"program", "+lyra+randomize+nodes=4"}}};
  return run;
}

// LRM 18.5.9: a condition whose diagram does not fit the budget, with too
// many answers to list, is drawn uniformly. Of the 32,640 pairs with x < y
// over 8 bits, x = k holds 255 - k of them, so x averages about 84.7, where
// drawing x first and then y above it would average 127.
TEST(RandomizeCallTest, ManyAnswersADiagramCannotHoldAreDrawnUniformly) {
  DrawRng rng{RandomSeed{40}};
  constexpr int kDraws = 2000;
  std::int64_t total = 0;
  for (int round = 0; round < kDraws; ++round) {
    BitVector<8> x = BitVector<8>::FromInt(0);
    BitVector<8> y = BitVector<8>::FromInt(0);
    RandomizeCall problem(
        ARunOfFourNodes(), rng, lyra::value::ObjectRef{}, false, kWrittenAt);
    const std::int64_t tx = TermOf(problem, x, kRand);
    const std::int64_t ty = TermOf(problem, y, kRand);
    problem.Require(problem.Less(tx, ty, false));
    ASSERT_TRUE(Answers(problem));
    problem.Commit();
    ASSERT_LT(x.ToInt64(), y.ToInt64());
    total += x.ToInt64();
  }
  // The mean of 2000 draws has a standard deviation of about 1.35, so 80 and
  // 90 lie three and a half of them or more from 84.7.
  EXPECT_GT(total, 80 * kDraws);
  EXPECT_LT(total, 90 * kDraws);
}

// LRM 18.5.9: a condition whose diagram does not fit the budget, with few
// answers, is drawn uniformly among them. a * b == 36 over 8 bits holds for
// 384 pairs: 128 with a odd, 128 with a twice an odd number, 128 with a four
// times one.
TEST(RandomizeCallTest, FewAnswersADiagramCannotHoldAreDrawnUniformly) {
  DrawRng rng{RandomSeed{41}};
  constexpr int kDraws = 1500;
  std::array<int, 3> by_twos{};
  for (int round = 0; round < kDraws; ++round) {
    BitVector<8> a = BitVector<8>::FromInt(0);
    BitVector<8> b = BitVector<8>::FromInt(0);
    BitVector<8> product = BitVector<8>::FromInt(36);
    RandomizeCall problem(
        ARunOfFourNodes(), rng, lyra::value::ObjectRef{}, false, kWrittenAt);
    const std::int64_t ta = TermOf(problem, a, kRand);
    const std::int64_t tb = TermOf(problem, b, kRand);
    problem.Require(problem.Equal(
        problem.Multiply(ta, tb),
        problem.Constant(&product, TypeOf<BitVector<8>>())));
    ASSERT_TRUE(Answers(problem));
    problem.Commit();
    ASSERT_EQ((a.ToInt64() * b.ToInt64()) % 256, 36);
    ++by_twos.at(
        static_cast<std::size_t>(
            std::countr_zero(static_cast<std::uint64_t>(a.ToInt64()))));
  }
  // A third each, within six standard deviations (about 110).
  for (const int count : by_twos) {
    EXPECT_GT(count, 390);
    EXPECT_LT(count, 610);
  }
}

// LRM 18.5.9 asks for a uniform draw. Where making one takes more work than a
// call may do, the call gives a solution all the same, or, in a run that asks
// for nothing else, stops as a limit of the tool. Of the pairs of 32 bits, one
// in four billion or so multiplies to 36, billions of them, and every bit of
// both is tied to the rest, so they are too many to list, too tied to count and
// too rare to be found by drawing.
TEST(RandomizeCallTest, ACallTheRunCannotDrawUniformlyGivesASolution) {
  lyra::runtime::Runtime uniform_only{lyra::runtime::RuntimeOptions{
      .command_line = {
          "program", "+lyra+randomize+nodes=4", "+lyra+randomize+uniform"}}};
  for (lyra::runtime::Runtime* const run :
       {&ARunOfFourNodes(), &uniform_only}) {
    DrawRng rng{RandomSeed{42}};
    BitVector<32> x = BitVector<32>::FromInt(0);
    BitVector<32> y = BitVector<32>::FromInt(0);
    BitVector<32> product = BitVector<32>::FromInt(36);
    RandomizeCall problem(
        *run, rng, lyra::value::ObjectRef{}, false, kWrittenAt);
    const std::int64_t tx = TermOf(problem, x, kRand);
    const std::int64_t ty = TermOf(problem, y, kRand);
    problem.Require(problem.Equal(
        problem.Multiply(tx, ty),
        problem.Constant(&product, TypeOf<BitVector<32>>())));
    if (run != &uniform_only) {
      ASSERT_TRUE(Answers(problem));
      problem.Commit();
      EXPECT_EQ((x.ToInt64() * y.ToInt64()) & 0xFFFFFFFF, 36);
      continue;
    }
    try {
      std::ignore = Answers(problem);
      ADD_FAILURE() << "the call drew without stopping";
    } catch (const lyra::SimulationError& error) {
      EXPECT_EQ(error.CausedBy(), lyra::SimulationError::Cause::kTheTool);
    }
  }
}

// What a call takes follows from the different questions it asks and not from
// how many of its variables ask the same one, so a call of many like products
// is drawn as evenly as a call of one, within the same work. Every fourth holds
// another number, which is a question of its own. What came before a call
// changes nothing it draws (LRM 18.14).
TEST(RandomizeCallTest, VariablesConstrainedAlikeAreWorkedOutOnce) {
  constexpr std::size_t kProducts = 60;
  using Drawn = std::vector<std::int64_t>;
  const auto draw = [](lyra::runtime::Runtime& run, std::size_t products) {
    DrawRng rng{RandomSeed{43}};
    std::vector<BitVector<64>> a(products, BitVector<64>::FromInt(0));
    std::vector<BitVector<64>> b(products, BitVector<64>::FromInt(0));
    std::vector<BitVector<64>> c(products, BitVector<64>::FromInt(0));
    BitVector<64> some = BitVector<64>::FromInt(100);
    BitVector<64> more = BitVector<64>::FromInt(1000);
    RandomizeCall problem(
        run, rng, lyra::value::ObjectRef{}, false, kWrittenAt);
    for (std::size_t i = 0; i < products; ++i) {
      const std::int64_t ta = TermOf(problem, a[i], kRand);
      const std::int64_t tb = TermOf(problem, b[i], kRand);
      const std::int64_t tc = TermOf(problem, c[i], kRand);
      BitVector<64>& least = i % 4 == 3 ? more : some;
      problem.Require(problem.Equal(tc, problem.Multiply(ta, tb)));
      problem.Require(problem.Less(
          problem.Named(Lent(least), &least, TypeOf<BitVector<64>>()), tc,
          false));
      problem.Require(problem.Less(ta, tb, false));
    }
    EXPECT_TRUE(Answers(problem));
    problem.Commit();
    Drawn drawn;
    for (std::size_t i = 0; i < products; ++i) {
      const auto ua = static_cast<std::uint64_t>(a[i].ToInt64());
      const auto ub = static_cast<std::uint64_t>(b[i].ToInt64());
      const auto uc = static_cast<std::uint64_t>(c[i].ToInt64());
      EXPECT_EQ(uc, ua * ub);
      EXPECT_LT(ua, ub);
      EXPECT_GT(uc, i % 4 == 3 ? 1000U : 100U);
      drawn.push_back(a[i].ToInt64());
      drawn.push_back(b[i].ToInt64());
    }
    return drawn;
  };
  const auto uniform_only = [] {
    return lyra::runtime::Runtime{lyra::runtime::RuntimeOptions{
        .command_line = {"program", "+lyra+randomize+uniform"}}};
  };
  lyra::runtime::Runtime fresh = uniform_only();
  const Drawn first = draw(fresh, kProducts);
  EXPECT_EQ(draw(fresh, kProducts), first);
  lyra::runtime::Runtime asked_before = uniform_only();
  std::ignore = draw(asked_before, 1);
  EXPECT_EQ(draw(asked_before, kProducts), first);
}

// LRM 18.5.9: `s -> d == 0` unordered makes s = 1 one draw in about 257; with
// `solve s before d` s is 1 half the time.
TEST(RandomizeCallTest, AnOrderingWeighsTheEarlierVariableOnItsOwn) {
  DrawRng rng{RandomSeed{8}};
  int unordered_ones = 0;
  int ordered_ones = 0;
  constexpr int kDraws = 2000;
  for (int i = 0; i < kDraws; ++i) {
    for (const bool ordered : {false, true}) {
      BitVector<1> s = BitVector<1>::FromInt(0);
      BitVector<8> d = BitVector<8>::FromInt(0);
      BitVector<8> zero = BitVector<8>::FromInt(0);
      RandomizeCall problem(
          TheRun(), rng, lyra::value::ObjectRef{}, false, kWrittenAt);
      const std::int64_t ts = TermOf(problem, s, kRand);
      const std::int64_t td = TermOf(problem, d, kRand);
      const std::int64_t tz = problem.Constant(&zero, TypeOf<BitVector<8>>());
      problem.Require(
          problem.LogicalOr(problem.LogicalNot(ts), problem.Equal(td, tz)));
      if (ordered) {
        problem.SolveBefore(Whole(problem, s), Whole(problem, d));
      }
      ASSERT_TRUE(Answers(problem));
      problem.Commit();
      (ordered ? ordered_ones : unordered_ones) +=
          static_cast<int>(s.ToInt64());
    }
  }
  EXPECT_LT(unordered_ones, 40);
  EXPECT_GT(ordered_ones, 900);
  EXPECT_LT(ordered_ones, 1100);
}

// LRM 18.5.13: a soft constraint holds wherever the hard ones allow it, and
// of two that conflict the later one wins.
TEST(RandomizeCallTest, ALaterSoftConstraintWinsAConflict) {
  DrawRng rng{RandomSeed{6}};
  BitVector<8> x = BitVector<8>::FromInt(0);
  BitVector<8> three = BitVector<8>::FromInt(3);
  BitVector<8> nine = BitVector<8>::FromInt(9);
  RandomizeCall problem(
      TheRun(), rng, lyra::value::ObjectRef{}, false, kWrittenAt);
  const std::int64_t tx = TermOf(problem, x, kRand);
  const std::array named{Whole(problem, x)};
  problem.Prefer(
      problem.Equal(tx, problem.Constant(&three, TypeOf<BitVector<8>>())),
      named);
  problem.Prefer(
      problem.Equal(tx, problem.Constant(&nine, TypeOf<BitVector<8>>())),
      named);
  ASSERT_TRUE(Answers(problem));
  problem.Commit();
  EXPECT_EQ(x.ToInt64(), 9);
}

// LRM 18.4.2: a randc variable takes every value of its range once before
// any value repeats, and a value the constraints rule out at one call is
// taken at a later one.
TEST(RandomizeCallTest, ACyclicVariableTakesEachValueOncePerCycle) {
  DrawRng rng{RandomSeed{12}};
  lyra::runtime::ConstraintCycle cycle(3, std::nullopt);
  for (int round = 0; round < 5; ++round) {
    std::array<int, 8> seen{};
    for (int call = 0; call < 8; ++call) {
      BitVector<3> y = BitVector<3>::FromInt(0);
      RandomizeCall problem(
          TheRun(), rng, lyra::value::ObjectRef{}, false, kWrittenAt);
      const std::int64_t term =
          TermOf(problem, y, lyra::support::RandomQualifier::kRandc, &cycle);
      ASSERT_GE(term, 0);
      ASSERT_TRUE(Answers(problem));
      problem.Commit();
      ++seen.at(static_cast<std::size_t>(y.ToInt64()));
    }
    for (const int count : seen) {
      EXPECT_EQ(count, 1);
    }
  }
}

// LRM 18.4.2: the permutation is computed anew whenever the constraints on the
// variable change, also at a call that then fails for a constraint on nothing
// it chooses.
TEST(RandomizeCallTest, AFailedCallsConstraintsChangeACycle) {
  DrawRng rng{RandomSeed{50}};
  lyra::runtime::ConstraintCycle cycle(3, std::nullopt);
  BitVector<3> y = BitVector<3>::FromInt(0);
  {
    RandomizeCall problem(
        TheRun(), rng, lyra::value::ObjectRef{}, false, kWrittenAt);
    std::ignore =
        TermOf(problem, y, lyra::support::RandomQualifier::kRandc, &cycle);
    ASSERT_TRUE(Answers(problem));
    problem.Commit();
  }
  ASSERT_EQ(cycle.Taken().size(), 1);
  BitVector<3> four = BitVector<3>::FromInt(4);
  BitVector<1> off = BitVector<1>::FromInt(0);
  RandomizeCall problem(
      TheRun(), rng, lyra::value::ObjectRef{}, false, kWrittenAt);
  const std::int64_t term =
      TermOf(problem, y, lyra::support::RandomQualifier::kRandc, &cycle);
  problem.Require(problem.Less(
      term, problem.Constant(&four, TypeOf<BitVector<3>>()), false));
  problem.Require(problem.Constant(&off, TypeOf<BitVector<1>>()));
  EXPECT_FALSE(Answers(problem));
  EXPECT_TRUE(cycle.Taken().empty());
}

// An ordering of the bits of another variable (LRM 18.5.9) is no constraint on
// a cyclic one, though a constraint on that one reads the bits.
TEST(RandomizeCallTest, AnOrderingOfAnotherVariableLeavesACycle) {
  DrawRng rng{RandomSeed{51}};
  lyra::runtime::ConstraintCycle cycle(3, std::nullopt);
  for (const std::size_t taken : {1, 2}) {
    BitVector<3> x = BitVector<3>::FromInt(0);
    BitVector<3> y = BitVector<3>::FromInt(0);
    RandomizeCall problem(
        TheRun(), rng, lyra::value::ObjectRef{}, false, kWrittenAt);
    const std::int64_t tx = TermOf(problem, x, kRand);
    const std::int64_t ty =
        TermOf(problem, y, lyra::support::RandomQualifier::kRandc, &cycle);
    problem.Require(problem.LogicalNot(problem.Equal(tx, ty)));
    if (taken == 2) {
      problem.SolveBefore(Bits(problem, x, 0, 1), Bits(problem, x, 1, 2));
    }
    ASSERT_TRUE(Answers(problem));
    problem.Commit();
    EXPECT_EQ(cycle.Taken().size(), taken);
  }
}

// LRM 18.5.3: a distribution draws only values of nonzero weight, an item
// whose weight is shared (`:/`) weighing its weight together and one whose
// weight is each value's (`:=`) weighing it once per value.
TEST(RandomizeCallTest, ADistributionDrawsByWeight) {
  DrawRng rng{RandomSeed{21}};
  const auto constant = [](RandomizeCall& problem, std::int64_t value) {
    BitVector<4> bits = BitVector<4>::FromInt(value);
    return problem.Constant(&bits, TypeOf<BitVector<4>>());
  };
  std::array<int, 16> seen{};
  constexpr int kDraws = 3000;
  for (int i = 0; i < kDraws; ++i) {
    BitVector<4> v = BitVector<4>::FromInt(9);
    BitVector<1> on = BitVector<1>::FromInt(1);
    RandomizeCall problem(
        TheRun(), rng, lyra::value::ObjectRef{}, false, kWrittenAt);
    const std::int64_t tv = TermOf(problem, v, kRand);
    const std::int64_t guard = problem.Constant(&on, TypeOf<BitVector<1>>());
    const std::int64_t dist = problem.Distribution(tv, false);
    problem.DistributionItem(
        dist, constant(problem, 0), constant(problem, 0), constant(problem, 1),
        true);
    problem.DistributionItem(
        dist, constant(problem, 1), constant(problem, 3), constant(problem, 2),
        false);
    problem.DistributionItem(
        dist, constant(problem, 15), constant(problem, 15),
        constant(problem, 0), true);
    problem.DistributionRequire(dist, guard);
    ASSERT_TRUE(Answers(problem));
    problem.Commit();
    ++seen.at(static_cast<std::size_t>(v.ToInt64()));
  }
  for (std::size_t value = 4; value < seen.size(); ++value) {
    EXPECT_EQ(seen.at(value), 0) << value;
  }
  EXPECT_GT(seen.at(0), 850);
  EXPECT_LT(seen.at(0), 1150);
}

// LRM 18.5.3: x is low nine times in ten where c holds, though two weights of
// y drawn beside it leave x only its high values where their sum is large,
// which no one bit of either weight says.
TEST(RandomizeCallTest, ADistributionIsWeighedBeforeWeightsTakeItsItem) {
  DrawRng rng{RandomSeed{22}};
  const auto constant = [](RandomizeCall& problem, std::int64_t value) {
    BitVector<5> bits = BitVector<5>::FromInt(value);
    return problem.Constant(&bits, TypeOf<BitVector<5>>());
  };
  int asked = 0;
  int high = 0;
  constexpr int kDraws = 1000;
  for (int i = 0; i < kDraws; ++i) {
    BitVector<5> x = BitVector<5>::FromInt(0);
    BitVector<5> y = BitVector<5>::FromInt(0);
    BitVector<5> v = BitVector<5>::FromInt(0);
    BitVector<5> w = BitVector<5>::FromInt(0);
    BitVector<1> c = BitVector<1>::FromInt(0);
    RandomizeCall problem(
        TheRun(), rng, lyra::value::ObjectRef{}, false, kWrittenAt);
    const std::int64_t tx = TermOf(problem, x, kRand);
    const std::int64_t ty = TermOf(problem, y, kRand);
    const std::int64_t tv = TermOf(problem, v, kRand);
    const std::int64_t tw = TermOf(problem, w, kRand);
    const std::int64_t tc = TermOf(problem, c, kRand);
    for (const std::int64_t term : {tx, ty}) {
      problem.Require(problem.Less(term, constant(problem, 8), false));
    }
    for (const std::int64_t weight : {tv, tw}) {
      problem.Require(problem.Less(constant(problem, 0), weight, false));
      problem.Require(problem.Less(weight, constant(problem, 16), false));
    }
    problem.Require(problem.LogicalOr(
        problem.Less(problem.Add(tv, tw), constant(problem, 13), false),
        problem.Less(constant(problem, 3), tx, false)));
    const auto low_and_high = [&](std::int64_t subject, std::int64_t low,
                                  std::int64_t high_weight,
                                  std::int64_t guard) {
      const std::int64_t dist = problem.Distribution(subject, false);
      problem.DistributionItem(
          dist, constant(problem, 0), constant(problem, 3), low, false);
      problem.DistributionItem(
          dist, constant(problem, 4), constant(problem, 7), high_weight, false);
      problem.DistributionRequire(dist, guard);
    };
    low_and_high(ty, tw, tv, Always(problem));
    low_and_high(tx, constant(problem, 9), constant(problem, 1), tc);
    ASSERT_TRUE(Answers(problem));
    problem.Commit();
    if (c.ToInt64() == 1) {
      ++asked;
      high += static_cast<int>(x.ToInt64() > 3);
    }
  }
  EXPECT_GT(asked, 300);
  EXPECT_GT(high * 100, asked * 4);
  EXPECT_LT(high * 100, asked * 18);
}

// LRM 18.5.12: a distribution any part of which has no value is not evaluated,
// so the call fails.
TEST(RandomizeCallTest, ADistributionWithAPartThatHasNoValueFails) {
  DrawRng rng{RandomSeed{23}};
  for (const int missing : {0, 1, 2, 3}) {
    BitVector<4> v = BitVector<4>::FromInt(9);
    BitVector<4> one = BitVector<4>::FromInt(1);
    RandomizeCall problem(
        TheRun(), rng, lyra::value::ObjectRef{}, false, kWrittenAt);
    const std::int64_t tv = TermOf(problem, v, kRand);
    const auto part = [&](int which) {
      return which == missing ? problem.NoElement(kWrittenAt)
                              : problem.Constant(&one, TypeOf<BitVector<4>>());
    };
    const std::int64_t dist = problem.Distribution(tv, false);
    problem.DistributionItem(dist, part(0), part(1), part(2), true);
    problem.DistributionDefault(dist, part(3));
    problem.DistributionRequire(dist, Always(problem));
    EXPECT_FALSE(problem.NextStep()) << missing;
    EXPECT_TRUE(problem.Failed()) << missing;
  }
}

// LRM 18.5.4: the members of a uniqueness constraint differ pairwise.
TEST(RandomizeCallTest, AUniqueSetDiffersPairwise) {
  DrawRng rng{RandomSeed{22}};
  for (int i = 0; i < 50; ++i) {
    std::array<BitVector<2>, 3> values{};
    BitVector<2> three = BitVector<2>::FromInt(3);
    BitVector<1> on = BitVector<1>::FromInt(1);
    RandomizeCall problem(
        TheRun(), rng, lyra::value::ObjectRef{}, false, kWrittenAt);
    const std::int64_t set = problem.UniqueSet();
    const std::int64_t limit = problem.Constant(&three, TypeOf<BitVector<2>>());
    for (BitVector<2>& value : values) {
      const std::int64_t term = TermOf(problem, value, kRand);
      problem.UniqueMember(set, term, Always(problem));
      problem.Require(problem.Less(term, limit, false));
    }
    problem.UniqueRequire(set, problem.Constant(&on, TypeOf<BitVector<1>>()));
    ASSERT_TRUE(Answers(problem));
    problem.Commit();
    EXPECT_NE(values[0].ToInt64(), values[1].ToInt64());
    EXPECT_NE(values[0].ToInt64(), values[2].ToInt64());
    EXPECT_NE(values[1].ToInt64(), values[2].ToInt64());
  }
}

// LRM 18.5.4: the members there are differ pairwise where the guard holds, and
// one that is not there may be anything. Every legal combination is drawn and
// no other, where there are more members than numbers, where one is held, and
// where one is never there.
TEST(RandomizeCallTest, OnlyTheMembersOfAUniqueSetThereAreDiffer) {
  // Each member's number, whether each is there, and the guard.
  using Drawn = std::vector<std::int64_t>;
  struct Asked {
    std::size_t members = 0;
    // Where they are held: the first member, whether the last is there, and the
    // guard.
    std::optional<std::int64_t> first;
    std::optional<std::int64_t> last_there;
    std::optional<std::int64_t> guard;
  };
  const auto agree = []<std::size_t kWidth>(
                         std::integral_constant<std::size_t, kWidth>,
                         const Asked& asked) {
    const std::size_t n = asked.members;
    const std::int64_t numbers = std::int64_t{1} << kWidth;
    std::set<Drawn> legal;
    const std::function<void(const Drawn&)> add = [&](const Drawn& so_far) {
      const std::size_t at = so_far.size();
      if (at == (2 * n) + 1) {
        for (std::size_t i = 0; i < n; ++i) {
          for (std::size_t j = 0; j < i; ++j) {
            if (so_far.back() == 1 && so_far[n + i] == 1 &&
                so_far[n + j] == 1 && so_far[i] == so_far[j]) {
              return;
            }
          }
        }
        legal.insert(so_far);
        return;
      }
      std::optional<std::int64_t> held;
      if (at == 0) {
        held = asked.first;
      } else if (at + 1 == 2 * n) {
        held = asked.last_there;
      } else if (at == 2 * n) {
        held = asked.guard;
      }
      for (std::int64_t i = 0; i < (at < n ? numbers : 2); ++i) {
        if (held.value_or(i) == i) {
          Drawn more = so_far;
          more.push_back(i);
          add(more);
        }
      }
    };
    add({});
    DrawRng rng{RandomSeed{22}};
    std::set<Drawn> seen;
    // One of them is missed by a chance of e^-30.
    for (std::size_t draw = 0; draw < 30 * legal.size(); ++draw) {
      std::vector<BitVector<kWidth>> values(n);
      std::vector<BitVector<1>> there(n);
      BitVector<1> guard = BitVector<1>::FromInt(0);
      RandomizeCall problem(
          TheRun(), rng, lyra::value::ObjectRef{}, false, kWrittenAt);
      const auto term_of = [&]<class T>(
                               T& storage, std::optional<std::int64_t> held) {
        if (!held.has_value()) {
          return TermOf(problem, storage, kRand);
        }
        storage = T::FromInt(*held);
        return problem.Constant(&storage, TypeOf<T>());
      };
      const std::int64_t set = problem.UniqueSet();
      for (std::size_t i = 0; i < n; ++i) {
        const std::int64_t value =
            term_of(values[i], i == 0 ? asked.first : std::nullopt);
        const std::int64_t present =
            term_of(there[i], i + 1 == n ? asked.last_there : std::nullopt);
        problem.UniqueMember(set, value, present);
      }
      problem.UniqueRequire(set, term_of(guard, asked.guard));
      ASSERT_TRUE(Answers(problem));
      problem.Commit();
      Drawn drawn;
      for (const BitVector<kWidth>& value : values) {
        drawn.push_back(value.ToInt64());
      }
      for (const BitVector<1>& one : there) {
        drawn.push_back(one.ToInt64());
      }
      drawn.push_back(guard.ToInt64());
      EXPECT_TRUE(legal.contains(drawn));
      seen.insert(std::move(drawn));
    }
    EXPECT_EQ(seen.size(), legal.size());
  };
  const std::integral_constant<std::size_t, 1> one_bit;
  const std::integral_constant<std::size_t, 2> two_bits;
  agree(one_bit, {.members = 4, .first = {}, .last_there = {}, .guard = {}});
  agree(two_bits, {.members = 3, .first = {}, .last_there = {}, .guard = 1});
  agree(two_bits, {.members = 3, .first = 2, .last_there = {}, .guard = 1});
  agree(two_bits, {.members = 3, .first = 1, .last_there = 0, .guard = {}});
  agree(two_bits, {.members = 3, .first = {}, .last_there = 0, .guard = 0});
}

// Members of more than a word differ where any bit of them does.
TEST(RandomizeCallTest, MembersOfAUniqueSetMayBeWiderThanAWord) {
  using Wide = BitVector<100>;
  DrawRng rng{RandomSeed{23}};
  int alike_and_not_there = 0;
  for (int i = 0; i < 300; ++i) {
    std::array<Wide, 3> values{};
    BitVector<1> there = BitVector<1>::FromInt(0);
    Wide none = Wide::FromInt(0);
    RandomizeCall problem(
        TheRun(), rng, lyra::value::ObjectRef{}, false, kWrittenAt);
    const std::int64_t set = problem.UniqueSet();
    const std::int64_t last_there = TermOf(problem, there, kRand);
    const std::int64_t zero = problem.Constant(&none, TypeOf<Wide>());
    for (Wide& value : values) {
      const std::int64_t term = TermOf(problem, value, kRand);
      problem.UniqueMember(
          set, term, &value == &values.back() ? last_there : Always(problem));
      // One bit at either end is all there is to choose.
      problem.Require(problem.Equal(
          BitsFrom(problem, term, 1, 98), BitsFrom(problem, zero, 1, 98)));
    }
    problem.UniqueRequire(set, Always(problem));
    ASSERT_TRUE(Answers(problem));
    problem.Commit();
    EXPECT_TRUE((values[0] != values[1]).IsTruthy());
    const bool alike = (values[0] == values[2]).IsTruthy() ||
                       (values[1] == values[2]).IsTruthy();
    EXPECT_FALSE(alike && there.IsTruthy());
    alike_and_not_there += alike ? 1 : 0;
  }
  // So it is in a third of all solutions.
  EXPECT_GT(alike_and_not_there, 50);
}

// What a set of values that differ takes to state follows how many they are,
// and not how many pairs they make.
TEST(RandomizeCallTest, AUniqueSetIsStatedAsLongAsItIs) {
  const auto bytes_of = [](std::uint32_t members) {
    const Place on{.at = 0};
    const Place set{.at = 1};
    std::vector<Told> text{TellHeld{.width = 1}, TellUniqueSet{}};
    for (std::uint32_t i = 0; i < members; ++i) {
      const Place value{.at = static_cast<std::uint32_t>(text.size())};
      text.emplace_back(
          TellVariable{
              .width = 32,
              .chosen = true,
              .cyclic = false,
              .members = std::nullopt,
              .within = std::nullopt});
      text.emplace_back(
          TellUniqueMember{
              .set = {.place = set}, .value = value, .present = on});
    }
    text.emplace_back(TellUniqueRequire{.set = set, .guard = on});
    const std::vector<std::uint64_t> held{1};
    const RandomizeWork work({.nodes = 1, .work = 1}, 1U << 24U);
    return ConstraintProblem(text, held, work).HeldBytes();
  };
  EXPECT_LT(bytes_of(512), 16 * bytes_of(64));
}

// LRM 11.4.13: a value is in a list where it equals one of what the list holds,
// a number, a random variable, or an element only some answers hold; 18.5.12:
// a list with an entry that has no value leaves whether it does with none.
TEST(RandomizeCallTest, AMembershipIsOfEveryValueNamed) {
  DrawRng rng{RandomSeed{24}};
  std::array<bool, 8> chosen{};
  const auto draw = [&]<std::size_t kWidth>(bool with_error) {
    using Bits = BitVector<kWidth>;
    Bits x = Bits::FromInt(0);
    Bits other = Bits::FromInt(0);
    BitVector<1> held = BitVector<1>::FromInt(0);
    RandomizeCall problem(
        TheRun(), rng, lyra::value::ObjectRef{}, false, kWrittenAt);
    const auto number = [&](std::int64_t value) {
      const Bits bits = Bits::FromInt(value);
      return problem.Constant(&bits, TypeOf<Bits>());
    };
    const std::int64_t of = TermOf(problem, x, kRand);
    const std::int64_t is_other = TermOf(problem, other, kRand);
    const std::int64_t present = TermOf(problem, held, kRand);
    problem.Require(problem.Equal(is_other, number(5)));
    const std::int64_t membership = problem.Membership(of);
    for (const std::int64_t value : {1, 2, 2}) {
      problem.MembershipValue(membership, number(value), Always(problem));
    }
    problem.MembershipValue(membership, is_other, Always(problem));
    problem.MembershipValue(membership, number(7), present);
    if (with_error) {
      problem.MembershipValue(
          membership, problem.NoElement(kWrittenAt), Always(problem));
    }
    problem.Require(problem.MembershipHolds(membership));
    EXPECT_FALSE(problem.NextStep());
    if (problem.Failed()) {
      return false;
    }
    problem.Commit();
    EXPECT_TRUE(x.ToInt64() != 7 || held.ToInt64() == 1);
    chosen.at(static_cast<std::size_t>(x.ToInt64())) = true;
    return true;
  };
  const std::array<bool, 8> every{false, true, true,  false,
                                  false, true, false, true};
  for (int i = 0; i < 100; ++i) {
    ASSERT_TRUE(draw.operator()<8>(false));
  }
  EXPECT_EQ(chosen, every);
  EXPECT_FALSE(draw.operator()<8>(true));
  // A value of more than a word.
  chosen = {};
  for (int i = 0; i < 100; ++i) {
    ASSERT_TRUE(draw.operator()<100>(false));
  }
  EXPECT_EQ(chosen, every);
}

// LRM 18.5.11: a variable a function is handed is chosen first and held after;
// LRM 18.6.3: a call that then fails leaves it as it was.
TEST(RandomizeCallTest, WhatIsChosenFirstIsHeldThenPutBack) {
  DrawRng rng{RandomSeed{23}};
  BitVector<8> x = BitVector<8>::FromInt(0);
  BitVector<8> y = BitVector<8>::FromInt(0);
  BitVector<8> seven = BitVector<8>::FromInt(7);
  RandomizeCall problem(
      TheRun(), rng, lyra::value::ObjectRef{}, false, kWrittenAt);
  const std::int64_t first_y = TermOf(problem, y, kRand);
  const std::int64_t first_x = TermOf(problem, x, kRand);
  problem.ComputationReads(problem.Computation(), first_y);
  problem.Require(
      problem.Equal(first_y, problem.Constant(&seven, TypeOf<BitVector<8>>())));
  problem.Require(problem.Less(first_x, first_y, false));
  ASSERT_TRUE(problem.NextStep());
  EXPECT_EQ(y.ToInt64(), 7);

  // The description is stated again, `y` held at what was chosen.
  const std::int64_t ty = TermOf(problem, y, kRand);
  const std::int64_t tx = TermOf(problem, x, kRand);
  problem.Require(problem.Less(ty, tx, false));
  problem.Require(problem.Less(tx, ty, false));
  EXPECT_FALSE(Answers(problem));
  problem.Abandon();
  EXPECT_EQ(y.ToInt64(), 0);
}

// LRM 18.5.7.1 with 18.5.13: a size a `foreach` waits for is chosen first
// under the soft constraints that reach it.
TEST(RandomizeCallTest, ASizeChosenFirstKeepsItsSoftConstraints) {
  DrawRng rng{RandomSeed{31}};
  int whole = 0;
  BitVector<32> three = BitVector<32>::FromInt(3);
  for (int n = 0; n < 20; ++n) {
    RandomizeCall problem(
        TheRun(), rng, lyra::value::ObjectRef{}, false, kWrittenAt);
    std::size_t chosen = 0;
    const std::int64_t array = problem.DeclareArray(
        Lent(whole), PartOf(whole),
        lyra::runtime::ArrayResizer{
            .max_size = std::numeric_limits<std::int64_t>::max(),
            .count = [] { return std::size_t{0}; },
            .resize = [&](std::size_t count) { chosen = count; },
            .snapshot = [] -> std::function<void()> { return [] {}; }},
        true, std::nullopt);
    EXPECT_EQ(array, 0);
    const std::int64_t size = problem.ArraySize(Lent(whole), 0);
    const std::array named{problem.PrimarySize(Lent(whole), Lent(whole))};
    problem.Prefer(
        problem.Equal(size, problem.Constant(&three, TypeOf<BitVector<32>>())),
        named);
    problem.Iterate(Lent(whole));
    ASSERT_TRUE(problem.NextStep());
    EXPECT_EQ(chosen, 3U);
  }
}

// An ordering naming one bit of a variable, which LRM 18.5.9 does not settle,
// chooses that bit first and leaves the others with the last set. Under
// `v[0] -> d == 0` and `v[1] -> d == 0`, `solve v[0] before d` sets v[0] half
// the time, and v[1] almost never while v[0] is clear, where ordering the
// whole of v would set v[1] alone a quarter of the time.
TEST(RandomizeCallTest, AnOrderingOfBitsChoosesOnlyThoseBitsFirst) {
  DrawRng rng{RandomSeed{41}};
  int low_set = 0;
  int high_alone = 0;
  constexpr int kDraws = 2000;
  for (int i = 0; i < kDraws; ++i) {
    BitVector<2> v = BitVector<2>::FromInt(0);
    BitVector<8> d = BitVector<8>::FromInt(0);
    BitVector<8> zero = BitVector<8>::FromInt(0);
    RandomizeCall problem(
        TheRun(), rng, lyra::value::ObjectRef{}, false, kWrittenAt);
    const std::int64_t tv = TermOf(problem, v, kRand);
    const std::int64_t td = TermOf(problem, d, kRand);
    const std::int64_t tz = problem.Constant(&zero, TypeOf<BitVector<8>>());
    const std::int64_t d_zero = problem.Equal(td, tz);
    for (const std::int64_t bit : {0, 1}) {
      problem.Require(problem.LogicalOr(
          problem.LogicalNot(BitsFrom(problem, tv, bit, 1)), d_zero));
    }
    problem.SolveBefore(Bits(problem, v, 0, 1), Whole(problem, d));
    ASSERT_TRUE(Answers(problem));
    problem.Commit();
    low_set += static_cast<int>(v.ToInt64() & 1);
    high_alone += static_cast<int>(v.ToInt64() == 2);
  }
  EXPECT_GT(low_set, 900);
  EXPECT_LT(low_set, 1100);
  EXPECT_LT(high_alone, 40);
}

// Two orderings that name two bits of one variable choose those two first and
// leave the bit between them with the last set, whether they are stated before
// the constraint reading the variable whole or after it, since LRM 18.5.9 gives
// an ordering the same force wherever it is written. Under `v == 0 || d == 0`
// each named bit is set half the time, and the bit between almost never where
// neither is.
TEST(RandomizeCallTest, OrderingsOfTwoBitsHoldWhereverTheyAreStated) {
  constexpr int kDraws = 2000;
  for (const bool orderings_first : {true, false}) {
    DrawRng rng{RandomSeed{44}};
    int low_set = 0;
    int both_set = 0;
    int between_alone = 0;
    for (int i = 0; i < kDraws; ++i) {
      BitVector<3> v = BitVector<3>::FromInt(0);
      BitVector<8> d = BitVector<8>::FromInt(0);
      BitVector<3> no_bits = BitVector<3>::FromInt(0);
      BitVector<8> zero = BitVector<8>::FromInt(0);
      RandomizeCall problem(
          TheRun(), rng, lyra::value::ObjectRef{}, false, kWrittenAt);
      const std::int64_t tv = TermOf(problem, v, kRand);
      const std::int64_t td = TermOf(problem, d, kRand);
      const auto order = [&] {
        problem.SolveBefore(Bits(problem, v, 0, 1), Whole(problem, d));
        problem.SolveBefore(Bits(problem, v, 2, 1), Whole(problem, d));
      };
      if (orderings_first) {
        order();
      }
      problem.Require(problem.LogicalOr(
          problem.Equal(tv, problem.Constant(&no_bits, TypeOf<BitVector<3>>())),
          problem.Equal(td, problem.Constant(&zero, TypeOf<BitVector<8>>()))));
      if (!orderings_first) {
        order();
      }
      ASSERT_TRUE(Answers(problem));
      problem.Commit();
      EXPECT_TRUE(v.ToInt64() == 0 || d.ToInt64() == 0);
      low_set += static_cast<int>((v.ToInt64() & 1) != 0);
      both_set += static_cast<int>((v.ToInt64() & 5) == 5);
      between_alone += static_cast<int>(v.ToInt64() == 2);
    }
    EXPECT_GT(low_set, 900) << orderings_first;
    EXPECT_LT(low_set, 1100) << orderings_first;
    EXPECT_GT(both_set, 400) << orderings_first;
    EXPECT_LT(both_set, 600) << orderings_first;
    EXPECT_LT(between_alone, 20) << orderings_first;
  }
}

// LRM 18.5.9: a variable ordered only before one that is chosen late is
// chosen with the latest set that keeps its ordering. With `c` before `d`
// before `e`, and `a` before `b`, `a` is chosen with `d`, not first beside
// `c`, which would set it half the time.
TEST(RandomizeCallTest, APartlyOrderedVariableIsChosenAsLateAsItCanBe) {
  DrawRng rng{RandomSeed{42}};
  int a_set = 0;
  constexpr int kDraws = 2000;
  for (int i = 0; i < kDraws; ++i) {
    BitVector<1> a = BitVector<1>::FromInt(0);
    BitVector<1> b = BitVector<1>::FromInt(0);
    BitVector<1> c = BitVector<1>::FromInt(0);
    BitVector<8> d = BitVector<8>::FromInt(0);
    BitVector<1> e = BitVector<1>::FromInt(0);
    BitVector<8> zero = BitVector<8>::FromInt(0);
    RandomizeCall problem(
        TheRun(), rng, lyra::value::ObjectRef{}, false, kWrittenAt);
    const std::int64_t ta = TermOf(problem, a, kRand);
    const std::int64_t tb = TermOf(problem, b, kRand);
    const std::int64_t tc = TermOf(problem, c, kRand);
    const std::int64_t td = TermOf(problem, d, kRand);
    const std::int64_t te = TermOf(problem, e, kRand);
    const std::int64_t d_zero =
        problem.Equal(td, problem.Constant(&zero, TypeOf<BitVector<8>>()));
    problem.Require(problem.LogicalOr(problem.LogicalNot(ta), d_zero));
    problem.Require(problem.LogicalOr(problem.LogicalNot(tc), d_zero));
    problem.Require(problem.Equal(tb, ta));
    problem.Require(problem.Equal(te, BitsFrom(problem, td, 0, 1)));
    problem.SolveBefore(Whole(problem, c), Whole(problem, d));
    problem.SolveBefore(Whole(problem, d), Whole(problem, e));
    problem.SolveBefore(Whole(problem, a), Whole(problem, b));
    ASSERT_TRUE(Answers(problem));
    problem.Commit();
    a_set += static_cast<int>(a.ToInt64());
  }
  // c is 1 half the time, forcing d == 0, and a is then 1 half the time;
  // where c is 0, a and d are drawn together and a == 1 is one pair of 257.
  // So a is 1 about a quarter of the time.
  EXPECT_GT(a_set, 400);
  EXPECT_LT(a_set, 600);
}

// LRM 18.5.9: orderings in force that lead from a bit back to itself are an
// error of the program, whether they name two variables each before the
// other or two parts of one variable that share a bit.
TEST(RandomizeCallTest, ACircleOfOrderingsIsAnError) {
  DrawRng rng{RandomSeed{43}};
  {
    BitVector<4> x = BitVector<4>::FromInt(0);
    BitVector<4> y = BitVector<4>::FromInt(0);
    RandomizeCall problem(
        TheRun(), rng, lyra::value::ObjectRef{}, false, kWrittenAt);
    const std::int64_t tx = TermOf(problem, x, kRand);
    const std::int64_t ty = TermOf(problem, y, kRand);
    problem.Require(problem.Less(tx, ty, false));
    problem.SolveBefore(Whole(problem, x), Whole(problem, y));
    problem.SolveBefore(Whole(problem, y), Whole(problem, x));
    EXPECT_THROW(std::ignore = Answers(problem), lyra::SimulationError);
  }
  {
    BitVector<4> v = BitVector<4>::FromInt(0);
    BitVector<4> limit = BitVector<4>::FromInt(15);
    RandomizeCall problem(
        TheRun(), rng, lyra::value::ObjectRef{}, false, kWrittenAt);
    const std::int64_t tv = TermOf(problem, v, kRand);
    problem.Require(problem.Less(
        tv, problem.Constant(&limit, TypeOf<BitVector<4>>()), false));
    problem.SolveBefore(Bits(problem, v, 2, 2), Bits(problem, v, 1, 2));
    EXPECT_THROW(std::ignore = Answers(problem), lyra::SimulationError);
  }
}

// The same where other constraints of the call, which share no variable with
// the orderings, have no answer: nothing the call draws decides whether the
// program is in error. It is so wherever those constraints are stated, and
// where a function waits for a variable of the circle (LRM 18.5.11).
TEST(RandomizeCallTest, ACircleOfOrderingsIsAnErrorBesideNoAnswer) {
  DrawRng rng{RandomSeed{49}};
  for (const bool awaited : {false, true}) {
    for (const bool circle_first : {false, true}) {
      BitVector<4> x = BitVector<4>::FromInt(0);
      BitVector<4> y = BitVector<4>::FromInt(0);
      BitVector<4> z = BitVector<4>::FromInt(0);
      BitVector<4> five = BitVector<4>::FromInt(5);
      RandomizeCall problem(
          TheRun(), rng, lyra::value::ObjectRef{}, false, kWrittenAt);
      const auto circle = [&] {
        const std::int64_t tx = TermOf(problem, x, kRand);
        std::ignore = TermOf(problem, y, kRand);
        problem.SolveBefore(Whole(problem, x), Whole(problem, y));
        problem.SolveBefore(Whole(problem, y), Whole(problem, x));
        if (awaited) {
          problem.ComputationReads(problem.Computation(), tx);
        }
      };
      if (circle_first) {
        circle();
      }
      const std::int64_t tz = TermOf(problem, z, kRand);
      const std::int64_t t5 = problem.Constant(&five, TypeOf<BitVector<4>>());
      problem.Require(problem.Less(tz, t5, false));
      problem.Require(problem.Less(t5, tz, false));
      if (!circle_first) {
        circle();
      }
      EXPECT_THROW(std::ignore = Answers(problem), lyra::SimulationError)
          << "awaited " << awaited << ", circle first " << circle_first;
    }
  }
}

// A part reached at a position the call chooses names no bits until the
// answer places it, which LRM 18.5.9 does not settle, so an ordering naming it
// fails the call. A position the call chooses first -- a variable a function
// is handed (LRM 18.5.11) -- is held by the time the description is stated
// again, and the ordering then names the bits it reaches.
TEST(RandomizeCallTest, AnOrderingOfAPartTheCallPlacesIsAnError) {
  DrawRng rng{RandomSeed{44}};
  {
    BitVector<4> v = BitVector<4>::FromInt(0);
    BitVector<2> k = BitVector<2>::FromInt(0);
    BitVector<4> d = BitVector<4>::FromInt(0);
    RandomizeCall problem(
        TheRun(), rng, lyra::value::ObjectRef{}, false, kWrittenAt);
    const std::int64_t tk = TermOf(problem, k, kRand);
    std::ignore = TermOf(problem, v, kRand);
    std::ignore = TermOf(problem, d, kRand);
    problem.SolveBefore(BitAt(problem, v, tk), Whole(problem, d));
    EXPECT_THROW(std::ignore = problem.NextStep(), lyra::SimulationError);
  }
  {
    BitVector<4> v = BitVector<4>::FromInt(0);
    BitVector<2> k = BitVector<2>::FromInt(0);
    BitVector<4> d = BitVector<4>::FromInt(0);
    RandomizeCall problem(
        TheRun(), rng, lyra::value::ObjectRef{}, false, kWrittenAt);
    const auto state = [&] {
      const std::int64_t tk = TermOf(problem, k, kRand);
      std::ignore = TermOf(problem, v, kRand);
      std::ignore = TermOf(problem, d, kRand);
      problem.ComputationReads(problem.Computation(), tk);
      problem.SolveBefore(BitAt(problem, v, tk), Whole(problem, d));
    };
    state();
    ASSERT_TRUE(problem.NextStep());
    state();
    EXPECT_FALSE(problem.NextStep());
    EXPECT_FALSE(problem.Failed());
  }
}

// LRM 18.11: a bit of a listed variable the call does not choose holds what
// it holds, so a position read from such bits is held, and an ordering naming
// the part it reaches orders those bits; one read from a chosen bit is a
// position the call places.
TEST(RandomizeCallTest, APositionReadFromBitsAListingHoldsIsHeld) {
  DrawRng rng{RandomSeed{48}};
  for (const bool from_chosen : {false, true}) {
    BitVector<4> v = BitVector<4>::FromInt(0);
    BitVector<4> k = BitVector<4>::FromInt(8);
    BitVector<4> d = BitVector<4>::FromInt(0);
    RandomizeCall problem(
        TheRun(), rng, lyra::value::ObjectRef{}, true, kWrittenAt);
    problem.Declare(
        Lent(k), PartOf(k), &k, TypeOf<BitVector<4>>(), true, nullptr, nullptr,
        std::nullopt, lyra::value::BitPositions{.lsb = 0, .width = 1});
    problem.Declare(
        Lent(v), PartOf(v), &v, TypeOf<BitVector<4>>(), true, nullptr, nullptr);
    problem.Declare(
        Lent(d), PartOf(d), &d, TypeOf<BitVector<4>>(), true, nullptr, nullptr);
    problem.HoldWhatIsNotChosen();
    const std::int64_t tk = problem.Named(Lent(k), &k, TypeOf<BitVector<4>>());
    problem.SolveBefore(
        BitAt(problem, v, BitsFrom(problem, tk, from_chosen ? 0 : 2, 2)),
        Whole(problem, d));
    if (from_chosen) {
      EXPECT_THROW(std::ignore = Answers(problem), lyra::SimulationError);
    } else {
      EXPECT_TRUE(Answers(problem));
    }
  }
}

// LRM 18.5.13.2: a disable naming a whole variable drops each soft constraint
// naming any part of it.
TEST(RandomizeCallTest, ADisableOfAWholeVariableDropsWhatNamesAPart) {
  DrawRng rng{RandomSeed{47}};
  int threes = 0;
  constexpr int kDraws = 200;
  for (int i = 0; i < kDraws; ++i) {
    BitVector<8> x = BitVector<8>::FromInt(0);
    BitVector<8> three = BitVector<8>::FromInt(3);
    RandomizeCall problem(
        TheRun(), rng, lyra::value::ObjectRef{}, false, kWrittenAt);
    const std::int64_t tx = TermOf(problem, x, kRand);
    const std::array named{Bits(problem, x, 0, 2)};
    problem.Prefer(
        problem.Equal(tx, problem.Constant(&three, TypeOf<BitVector<8>>())),
        named);
    problem.DisableSoft(problem.PrimaryEveryPart(Lent(x)), Always(problem));
    ASSERT_TRUE(Answers(problem));
    problem.Commit();
    threes += static_cast<int>(x.ToInt64() == 3);
  }
  EXPECT_LT(threes, 10);
}

// LRM 18.5.13.2: a disable drops each soft constraint whose own expression
// names the variable, and not one only the condition it is under names. Of
// `p -> soft (x == 3)` and `soft (!p || x == 9)`, `disable soft p` drops the
// second alone.
TEST(RandomizeCallTest, ADisableDropsOnlyWhatNamesTheVariableDirectly) {
  DrawRng rng{RandomSeed{45}};
  BitVector<1> p = BitVector<1>::FromInt(0);
  BitVector<8> x = BitVector<8>::FromInt(0);
  BitVector<8> three = BitVector<8>::FromInt(3);
  BitVector<8> nine = BitVector<8>::FromInt(9);
  RandomizeCall problem(
      TheRun(), rng, lyra::value::ObjectRef{}, false, kWrittenAt);
  const std::int64_t tp = TermOf(problem, p, kRand);
  const std::int64_t tx = TermOf(problem, x, kRand);
  problem.Require(tp);
  const std::array first{Whole(problem, x)};
  problem.Prefer(
      problem.LogicalOr(
          problem.LogicalNot(tp),
          problem.Equal(tx, problem.Constant(&three, TypeOf<BitVector<8>>()))),
      first);
  const std::array second{Whole(problem, p), Whole(problem, x)};
  problem.Prefer(
      problem.LogicalOr(
          problem.LogicalNot(tp),
          problem.Equal(tx, problem.Constant(&nine, TypeOf<BitVector<8>>()))),
      second);
  problem.DisableSoft(Whole(problem, p), Always(problem));
  ASSERT_TRUE(Answers(problem));
  problem.Commit();
  EXPECT_EQ(x.ToInt64(), 3);
}

// LRM 18.5.13.1: a soft distribution ranks among the soft constraints where it
// was stated, so a later soft constraint outranks it; and a disable drops it
// as any other (LRM 18.5.13.2).
TEST(RandomizeCallTest, ASoftDistributionRanksWhereItWasStated) {
  DrawRng rng{RandomSeed{46}};
  const auto constant = [](RandomizeCall& problem, std::int64_t value) {
    BitVector<4> bits = BitVector<4>::FromInt(value);
    return problem.Constant(&bits, TypeOf<BitVector<4>>());
  };
  int fives = 0;
  constexpr int kDraws = 320;
  for (int i = 0; i < kDraws; ++i) {
    for (const bool disabled : {false, true}) {
      BitVector<4> y = BitVector<4>::FromInt(0);
      BitVector<1> on = BitVector<1>::FromInt(1);
      RandomizeCall problem(
          TheRun(), rng, lyra::value::ObjectRef{}, false, kWrittenAt);
      const std::int64_t ty = TermOf(problem, y, kRand);
      const std::array named{Whole(problem, y)};
      const std::int64_t dist = problem.Distribution(ty, false);
      problem.DistributionItem(
          dist, constant(problem, 5), constant(problem, 5),
          constant(problem, 1), true);
      problem.DistributionPrefer(
          dist, problem.Constant(&on, TypeOf<BitVector<1>>()), named);
      if (disabled) {
        problem.DisableSoft(Whole(problem, y), Always(problem));
      } else {
        problem.Prefer(problem.Equal(ty, constant(problem, 3)), named);
      }
      ASSERT_TRUE(Answers(problem));
      problem.Commit();
      if (!disabled) {
        EXPECT_EQ(y.ToInt64(), 3);
      } else {
        fives += static_cast<int>(y.ToInt64() == 5);
      }
    }
  }
  // Uniform over sixteen values: about 20 of 320, never all of them.
  EXPECT_LT(fives, 60);
}

// LRM 18.14: what a seed gives follows from the call alone, also where what the
// run keeps of its calls has grown past what it may hold and is let go, once
// while this call is still being stated.
TEST(RandomizeCallTest, ACallOutlivesWhatTheRunLetsGo) {
  lyra::runtime::Runtime run;
  using Drawn = std::tuple<std::int64_t, std::int64_t>;
  const auto draw = [&](const std::function<void()>& meanwhile) -> Drawn {
    DrawRng rng{RandomSeed{47}};
    BitVector<8> x = BitVector<8>::FromInt(0);
    BitVector<8> y = BitVector<8>::FromInt(0);
    BitVector<8> held = BitVector<8>::FromInt(40);
    RandomizeCall problem(
        run, rng, lyra::value::ObjectRef{}, false, kWrittenAt);
    const std::int64_t tx = TermOf(problem, x, kRand);
    const std::int64_t ty = TermOf(problem, y, kRand);
    problem.Require(problem.Less(tx, ty, false));
    meanwhile();
    const std::int64_t th =
        problem.Named(Lent(held), &held, TypeOf<BitVector<8>>());
    problem.Require(problem.Equal(problem.Add(tx, ty), th));
    EXPECT_TRUE(Answers(problem));
    problem.Commit();
    EXPECT_LT(x.ToInt64(), y.ToInt64());
    EXPECT_EQ((x.ToInt64() + y.ToInt64()) % 256, 40);
    return {x.ToInt64(), y.ToInt64()};
  };
  // Calls no two of which state one thing, the bits of a call's number being
  // which operations it begins with, that together state far more than is kept.
  const auto state_much = [&] {
    constexpr std::uint32_t kNumberBits = 12;
    constexpr int kLength = 256;
    DrawRng rng{RandomSeed{48}};
    for (std::uint32_t number = 0; number < 1U << kNumberBits; ++number) {
      BitVector<8> x = BitVector<8>::FromInt(0);
      RandomizeCall problem(
          run, rng, lyra::value::ObjectRef{}, false, kWrittenAt);
      std::int64_t term = TermOf(problem, x, kRand);
      for (std::uint32_t bit = 0; bit < kNumberBits; ++bit) {
        term = ((number >> bit) & 1U) != 0 ? problem.Negate(term)
                                           : problem.BitwiseNot(term);
      }
      for (int i = 0; i < kLength; ++i) {
        term = problem.BitwiseNot(term);
      }
    }
  };
  const auto nothing = [] {};
  const Drawn first = draw(nothing);
  EXPECT_EQ(draw(nothing), first);
  EXPECT_EQ(draw(state_much), first);
  EXPECT_EQ(draw(nothing), first);
}

// What the run keeps is bounded by what it counts, so the words of a number
// and the bits a thing told lists are counted where they are kept.
TEST(RandomizeCallTest, WhatIsKeptIsCountedWithTheNumbersItHolds) {
  constexpr std::size_t kWords = 1U << 14U;
  constexpr std::size_t kBytes = kWords * sizeof(std::uint64_t);
  constexpr std::uint32_t kWidth = kWords * 64;
  const std::array<Told, 1> text{TellHeld{.width = kWidth}};
  const std::vector<std::uint64_t> held(kWords, 1);
  const RandomizeWork work({.nodes = 1, .work = 1}, 1);
  EXPECT_GE(ConstraintProblem(text, held, work).HeldBytes(), kBytes);

  const Told listed = TellChosenBits{
      .variable = {},
      .width = kWidth,
      .chosen = std::vector<BitRun>(kWords, BitRun{.first = 0, .width = 1})};
  StatedTexts texts;
  std::ignore = texts.Follow(texts.Start(), listed);
  EXPECT_GE(texts.HeldBytes(), kWords * sizeof(BitRun));
}

}  // namespace
