#include "lyra/runtime/constraint_sampler.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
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
#include "lyra/runtime/constraint_bdd.hpp"
#include "lyra/runtime/constraint_circuit.hpp"
#include "lyra/runtime/constraint_sat.hpp"
#include "lyra/runtime/decision_order.hpp"
#include "lyra/runtime/independent_draw.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/randomize_work.hpp"
#include "lyra/runtime/rng.hpp"
#include "tests/base/written_at.hpp"
#include "tests/framework/chi_squared.hpp"

namespace {

using lyra::runtime::CircuitBits;
using lyra::runtime::CircuitFunction;
using lyra::runtime::CircuitLiteral;
using lyra::runtime::ConstraintBdd;
using lyra::runtime::ConstraintCircuit;
using lyra::runtime::ConstraintSampler;
using lyra::runtime::ConstraintSat;
using lyra::runtime::DecisionOrderOf;
using lyra::runtime::DrawBelow;
using lyra::runtime::DrawRng;
using lyra::runtime::IndependentDrawOf;
using lyra::runtime::kFalseLiteral;
using lyra::runtime::kTrueLiteral;
using lyra::runtime::Natural;
using lyra::runtime::QuestionBudget;
using lyra::runtime::RandomizeWork;
using lyra::runtime::RandomSeed;
using lyra::runtime::ScheduledConditionOf;

constexpr std::size_t kRoomy = std::size_t{1} << 16U;
constexpr std::size_t kCramped = 4;

// What a question plans on whose diagrams may each make `nodes` nodes.
auto PlanOf(std::size_t nodes) -> QuestionBudget {
  return {.nodes = nodes, .work = std::size_t{1} << 23U};
}

// The work of a call that never runs out of it.
auto EndlessWork(std::size_t node_budget) -> RandomizeWork {
  return {PlanOf(node_budget), std::numeric_limits<std::size_t>::max()};
}

// A sampler of values some draw of which is seen to be kept.
auto SamplerOf(
    const ConstraintCircuit& c, CircuitLiteral condition,
    std::span<const std::uint32_t> inputs, RandomizeWork& work)
    -> ConstraintSampler {
  return ConstraintSampler::Of(
             c, condition, inputs, PlanOf(work.NodeBudget()), work)
      .value();
}

// The value of each of `bits` where input `i` holds `inputs[i]`.
auto ValuesOf(
    const ConstraintCircuit& c, const CircuitBits& bits,
    const std::vector<bool>& inputs) -> std::vector<bool> {
  return CircuitFunction(c, bits).At(inputs);
}

auto Inputs(ConstraintCircuit& c, std::size_t width) -> CircuitBits {
  CircuitBits out;
  for (std::size_t i = 0; i < width; ++i) {
    out.push_back(c.Input());
  }
  return out;
}

auto ConstantOf(std::uint64_t value, std::size_t width) -> CircuitBits {
  CircuitBits bits;
  for (std::size_t i = 0; i < width; ++i) {
    bits.push_back(((value >> i) & 1U) != 0 ? kTrueLiteral : kFalseLiteral);
  }
  return bits;
}

auto ValueOf(
    const ConstraintCircuit& c, const CircuitBits& bits,
    const std::vector<bool>& inputs) -> std::uint64_t {
  const std::vector<bool> held = ValuesOf(c, bits, inputs);
  std::uint64_t out = 0;
  for (std::size_t i = 0; i < held.size(); ++i) {
    out |= std::uint64_t{held[i]} << i;
  }
  return out;
}

auto AllInputs(const ConstraintCircuit& c) -> std::vector<std::uint32_t> {
  std::vector<std::uint32_t> out;
  for (std::uint32_t i = 0; i < c.InputCount(); ++i) {
    out.push_back(i);
  }
  return out;
}

auto SignedOf(std::uint64_t value, std::size_t width) -> std::int64_t {
  const std::uint64_t sign = std::uint64_t{1} << (width - 1);
  return static_cast<std::int64_t>(value ^ sign) -
         static_cast<std::int64_t>(sign);
}

// The arithmetic a circuit states agrees with the machine's at every pair of
// four-bit values, signed and unsigned (LRM 11.4.3, 11.4.4, 11.4.10).
TEST(ConstraintCircuitTest, ArithmeticAgreesWithTheMachineAtEveryValue) {
  constexpr std::size_t kWidth = 4;
  constexpr std::uint64_t kMask = (1U << kWidth) - 1;
  ConstraintCircuit c;
  const CircuitBits a = Inputs(c, kWidth);
  const CircuitBits b = Inputs(c, kWidth);
  const CircuitBits sum = c.Add(a, b);
  const CircuitBits difference = c.Sub(a, b);
  const CircuitBits product = c.Mul(a, b);
  const CircuitBits quotient = c.Div(a, b, false);
  const CircuitBits remainder = c.Rem(a, b, false);
  const CircuitBits signed_quotient = c.Div(a, b, true);
  const CircuitBits signed_remainder = c.Rem(a, b, true);
  const CircuitBits left = c.ShiftLeft(a, b);
  const CircuitBits right = c.ShiftRight(a, b, false);
  const CircuitBits arithmetic = c.ShiftRight(a, b, true);
  const CircuitLiteral less = c.Less(a, b, false);
  const CircuitLiteral signed_less = c.Less(a, b, true);
  for (std::uint64_t x = 0; x <= kMask; ++x) {
    for (std::uint64_t y = 0; y <= kMask; ++y) {
      std::vector<bool> in;
      for (std::size_t i = 0; i < kWidth; ++i) {
        in.push_back(((x >> i) & 1U) != 0);
      }
      for (std::size_t i = 0; i < kWidth; ++i) {
        in.push_back(((y >> i) & 1U) != 0);
      }
      const std::int64_t sx = SignedOf(x, kWidth);
      const std::int64_t sy = SignedOf(y, kWidth);
      EXPECT_EQ(ValueOf(c, sum, in), (x + y) & kMask);
      EXPECT_EQ(ValueOf(c, difference, in), (x - y) & kMask);
      EXPECT_EQ(ValueOf(c, product, in), (x * y) & kMask);
      EXPECT_EQ(ValueOf(c, quotient, in), y == 0 ? 0 : x / y);
      EXPECT_EQ(ValueOf(c, remainder, in), y == 0 ? 0 : x % y);
      EXPECT_EQ(
          ValueOf(c, signed_quotient, in),
          y == 0 ? 0 : static_cast<std::uint64_t>(sx / sy) & kMask);
      EXPECT_EQ(
          ValueOf(c, signed_remainder, in),
          y == 0 ? 0 : static_cast<std::uint64_t>(sx % sy) & kMask);
      EXPECT_EQ(ValueOf(c, left, in), y >= kWidth ? 0 : (x << y) & kMask);
      EXPECT_EQ(ValueOf(c, right, in), y >= kWidth ? 0 : x >> y);
      EXPECT_EQ(
          ValueOf(c, arithmetic, in),
          static_cast<std::uint64_t>(sx >> std::min<std::uint64_t>(y, 63)) &
              kMask);
      EXPECT_EQ(ValuesOf(c, {less}, in).front(), x < y);
      EXPECT_EQ(ValuesOf(c, {signed_less}, in).front(), sx < sy);
    }
  }
}

// Arithmetic over small numbers in a wide type is the machine's, and takes as
// many gates in a type of any width: numbers of three bits, extended by their
// sign and by zeros.
TEST(ConstraintCircuitTest, SmallNumbersCostTheSameInAnyWidth) {
  constexpr std::size_t kChosen = 3;
  for (const auto& [a_signed, b_signed] :
       {std::pair{false, false}, std::pair{false, true}, std::pair{true, false},
        std::pair{true, true}}) {
    std::vector<std::uint32_t> gates;
    for (const std::size_t width : {12U, 40U}) {
      const std::uint64_t mask = (std::uint64_t{1} << width) - 1;
      ConstraintCircuit c;
      const CircuitBits a =
          ConstraintCircuit::Resize(Inputs(c, kChosen), width, a_signed);
      const CircuitBits b =
          ConstraintCircuit::Resize(Inputs(c, kChosen), width, b_signed);
      const CircuitBits sum = c.Add(a, b);
      const CircuitBits difference = c.Sub(a, b);
      const CircuitBits negated = c.Neg(a);
      const CircuitBits product = c.Mul(a, b);
      const CircuitBits quotient = c.Div(a, b, true);
      const CircuitBits remainder = c.Rem(a, b, true);
      const CircuitBits truths{
          c.Equal(a, b), c.Less(a, b, false), c.Less(a, b, true)};
      const std::uint32_t so_far = c.NodeCount();
      const CircuitBits unsigned_quotient = c.Div(a, b, false);
      const CircuitBits unsigned_remainder = c.Rem(a, b, false);
      // Read as unsigned, a number below zero is no small one.
      gates.push_back(a_signed || b_signed ? so_far : c.NodeCount());
      for (std::uint64_t at = 0; at < 1U << (2 * kChosen); ++at) {
        std::vector<bool> in;
        for (std::size_t i = 0; i < 2 * kChosen; ++i) {
          in.push_back(((at >> i) & 1U) != 0);
        }
        const std::uint64_t x = ValueOf(c, a, in);
        const std::uint64_t y = ValueOf(c, b, in);
        const std::int64_t sx = SignedOf(x, width);
        const std::int64_t sy = SignedOf(y, width);
        ASSERT_EQ(sx, a_signed ? SignedOf(at % 8, kChosen) : at % 8);
        EXPECT_EQ(ValueOf(c, sum, in), (x + y) & mask);
        EXPECT_EQ(ValueOf(c, difference, in), (x - y) & mask);
        EXPECT_EQ(ValueOf(c, negated, in), -x & mask);
        EXPECT_EQ(ValueOf(c, product, in), (x * y) & mask);
        EXPECT_EQ(
            ValueOf(c, quotient, in),
            y == 0 ? 0 : static_cast<std::uint64_t>(sx / sy) & mask);
        EXPECT_EQ(
            ValueOf(c, remainder, in),
            y == 0 ? 0 : static_cast<std::uint64_t>(sx % sy) & mask);
        EXPECT_EQ(ValueOf(c, unsigned_quotient, in), y == 0 ? 0 : x / y);
        EXPECT_EQ(ValueOf(c, unsigned_remainder, in), y == 0 ? 0 : x % y);
        EXPECT_EQ(
            ValuesOf(c, truths, in),
            (std::vector<bool>{x == y, x < y, sx < sy}));
      }
    }
    EXPECT_EQ(gates.front(), gates.back());
  }
}

// Whether `counts`, drawn from `solutions` equally likely values, are as even
// as a uniform draw makes them all but about once in a million runs.
auto LooksUniform(
    const std::map<std::vector<bool>, int>& counts, std::size_t solutions,
    int draws) -> bool {
  constexpr double kUnlikely = 4.75;
  // A value never drawn has no count.
  std::vector<lyra::test::Cell> cells(
      solutions,
      {.expected = static_cast<double>(draws) / static_cast<double>(solutions),
       .seen = 0});
  std::size_t next = 0;
  for (const auto& [value, count] : counts) {
    cells.at(next++).seen = count;
  }
  return lyra::test::ChiSquaredDeviate(cells) < kUnlikely;
}

struct Shape {
  const char* name;
  std::size_t solutions;
  CircuitLiteral (*build)(ConstraintCircuit&);
};

// A constraint on x alone and one on y alone, each through a bit of its own:
// t == (x > 2) and s -> y == 1.
auto EachBounded(
    ConstraintCircuit& c, const CircuitBits& x, const CircuitBits& y)
    -> CircuitLiteral {
  const CircuitLiteral t = c.Input();
  const CircuitLiteral s = c.Input();
  const CircuitLiteral above = c.Less(ConstantOf(2, x.size()), x, false);
  return c.And(
      c.Xor(t, above).Negated(),
      c.Or(s.Negated(), c.Equal(y, ConstantOf(1, y.size()))));
}

// x < y, where the solutions are many and alike; the LRM's own `s -> d == 0`
// drawn whole, where one solution stands alone beside a run of them; an easy
// region beside a few scattered solutions, where a solver reaches some values
// first; and values tied to each other, one computed from another or not.
constexpr std::array kShapes{
    Shape{
        .name = "x < y",
        .solutions = 28,
        .build =
            [](ConstraintCircuit& c) {
              const CircuitBits x = Inputs(c, 3);
              const CircuitBits y = Inputs(c, 3);
              return c.Less(x, y, false);
            }},
    Shape{
        .name = "s -> d == 0",
        .solutions = 33,
        .build =
            [](ConstraintCircuit& c) {
              const CircuitBits s = Inputs(c, 1);
              const CircuitBits d = Inputs(c, 5);
              return c.Or(s[0].Negated(), c.Equal(d, ConstantOf(0, 5)));
            }},
    // Five-bit x == 0 has 32 solutions; x * y == 21 modulo 32 has one y for
    // each odd x, 15 of them above 1.
    Shape{
        .name = "x == 0 or x * y == 21, x > 1",
        .solutions = 47,
        .build =
            [](ConstraintCircuit& c) {
              const CircuitBits x = Inputs(c, 5);
              const CircuitBits y = Inputs(c, 5);
              return c.Or(
                  c.Equal(x, ConstantOf(0, 5)),
                  c.And(
                      c.Equal(c.Mul(x, y), ConstantOf(21, 5)),
                      c.Less(ConstantOf(1, 5), x, false)));
            }},
    // s holds for one value of x and leaves all eight where it is 0.
    Shape{
        .name = "y == x, t == (x > 2), s -> y == 1",
        .solutions = 9,
        .build =
            [](ConstraintCircuit& c) {
              const CircuitBits x = Inputs(c, 3);
              const CircuitBits y = Inputs(c, 3);
              return c.And(c.Equal(y, x), EachBounded(c, x, y));
            }},
    // Each pair of bits is one of three, and s leaves four values of x.
    Shape{
        .name = "(x & y) == 0, t == (x > 2), s -> y == 1",
        .solutions = 31,
        .build =
            [](ConstraintCircuit& c) {
              const CircuitBits x = Inputs(c, 3);
              const CircuitBits y = Inputs(c, 3);
              return c.And(
                  c.Equal(c.And(x, y), ConstantOf(0, 3)), EachBounded(c, x, y));
            }},
    // Each value is stated from the other, so one of the two is chosen.
    Shape{
        .name = "x == y + 1, y == x - 1",
        .solutions = 8,
        .build =
            [](ConstraintCircuit& c) {
              const CircuitBits x = Inputs(c, 3);
              const CircuitBits y = Inputs(c, 3);
              return c.And(
                  c.Equal(x, c.Add(y, ConstantOf(1, 3))),
                  c.Equal(y, c.Sub(x, ConstantOf(1, 3))));
            }},
    // x is stated twice, which states y from z, and z is fixed but for a bit.
    Shape{
        .name = "x == y, x == z * 3, z[2:1] == 2",
        .solutions = 2,
        .build =
            [](ConstraintCircuit& c) {
              const CircuitBits x = Inputs(c, 3);
              const CircuitBits y = Inputs(c, 3);
              const CircuitBits z = Inputs(c, 3);
              return c.And(
                  c.And(c.Equal(x, y), c.Equal(x, c.Mul(z, ConstantOf(3, 3)))),
                  c.And(z[1].Negated(), z[2]));
            }},
    // A bit unlike another, stated of single bits rather than of a value.
    Shape{
        .name = "x != y of one bit, y == (z < 3)",
        .solutions = 8,
        .build =
            [](ConstraintCircuit& c) {
              const CircuitLiteral x = c.Input();
              const CircuitLiteral y = c.Input();
              const CircuitBits z = Inputs(c, 3);
              return c.And(
                  c.Xor(x, y),
                  c.Xor(y, c.Less(z, ConstantOf(3, 3), false)).Negated());
            }},
    // z is a term of a sum the two others give.
    Shape{
        .name = "x * y == z + 1",
        .solutions = 64,
        .build =
            [](ConstraintCircuit& c) {
              const CircuitBits x = Inputs(c, 3);
              const CircuitBits y = Inputs(c, 3);
              const CircuitBits z = Inputs(c, 3);
              return c.Equal(c.Mul(x, y), c.Add(z, ConstantOf(1, 3)));
            }},
    Shape{
        .name = "z - w == x * y",
        .solutions = 64,
        .build =
            [](ConstraintCircuit& c) {
              const CircuitBits z = Inputs(c, 2);
              const CircuitBits w = Inputs(c, 2);
              const CircuitBits x = Inputs(c, 2);
              const CircuitBits y = Inputs(c, 2);
              return c.Equal(c.Sub(z, w), c.Mul(x, y));
            }},
    // Any of the three is given by the others, and one of them is bounded.
    Shape{
        .name = "x + y == z, z < 3",
        .solutions = 24,
        .build =
            [](ConstraintCircuit& c) {
              const CircuitBits x = Inputs(c, 3);
              const CircuitBits y = Inputs(c, 3);
              const CircuitBits z = Inputs(c, 3);
              return c.And(
                  c.Equal(c.Add(x, y), z), c.Less(z, ConstantOf(3, 3), false));
            }},
    // x equals two things, one of them read from x itself, in either order. y
    // and z multiply to 0, 1, 2 and 3 in 8, 2, 4 and 2 ways, and w covers those
    // in 4, 2, 2 and 1.
    Shape{
        .name = "x == (x & w), x == y * z",
        .solutions = 46,
        .build =
            [](ConstraintCircuit& c) {
              const CircuitBits x = Inputs(c, 2);
              const CircuitBits y = Inputs(c, 2);
              const CircuitBits z = Inputs(c, 2);
              const CircuitBits w = Inputs(c, 2);
              return c.And(c.Equal(x, c.And(x, w)), c.Equal(x, c.Mul(y, z)));
            }},
    Shape{
        .name = "x == y * z, x == (x & w)",
        .solutions = 46,
        .build =
            [](ConstraintCircuit& c) {
              const CircuitBits w = Inputs(c, 2);
              const CircuitBits x = Inputs(c, 2);
              const CircuitBits y = Inputs(c, 2);
              const CircuitBits z = Inputs(c, 2);
              return c.And(c.Equal(x, c.Mul(y, z)), c.Equal(x, c.And(x, w)));
            }},
};

// The drawn values spread evenly over the assignments making the condition
// true (LRM 18.5.9), whether its decision diagram fits the budget or not.
TEST(ConstraintSamplerTest, EveryDrawIsUniform) {
  for (const std::size_t budget : {kRoomy, kCramped}) {
    SCOPED_TRACE("budget " + std::to_string(budget));
    for (const Shape& shape : kShapes) {
      SCOPED_TRACE(shape.name);
      ConstraintCircuit c;
      const CircuitLiteral condition = shape.build(c);
      const std::vector<std::uint32_t> inputs = AllInputs(c);
      RandomizeWork work = EndlessWork(budget);
      const ConstraintSampler sampler = SamplerOf(c, condition, inputs, work);
      DrawRng rng{RandomSeed{1}};
      std::map<std::vector<bool>, int> seen;
      const int draws = static_cast<int>(shape.solutions) * 300;
      for (int i = 0; i < draws; ++i) {
        const std::optional<std::vector<bool>> value = sampler.Draw(rng, work);
        ASSERT_TRUE(value.has_value());
        ASSERT_TRUE(ValuesOf(c, {condition}, *value).front());
        ++seen[*value];
      }
      EXPECT_EQ(seen.size(), shape.solutions);
      EXPECT_TRUE(LooksUniform(seen, shape.solutions, draws));
    }
  }
}

// Values nothing ties together are drawn apart, so what no diagram of the
// budget holds is drawn however rare a value of all of them together is: six
// products each below 4 of 512, one assignment in a hundred billion of which
// holds all six, and each held by more pairs than are listed.
TEST(ConstraintSamplerTest, WhatNothingTiesTogetherIsDrawnApart) {
  constexpr std::size_t kWidth = 9;
  ConstraintCircuit c;
  CircuitLiteral condition = kTrueLiteral;
  for (int i = 0; i < 6; ++i) {
    const CircuitBits x = Inputs(c, kWidth);
    const CircuitBits y = Inputs(c, kWidth);
    condition =
        c.And(condition, c.Less(c.Mul(x, y), ConstantOf(4, kWidth), false));
  }
  RandomizeWork work = EndlessWork(kCramped);
  const ConstraintSampler sampler = SamplerOf(c, condition, AllInputs(c), work);
  DrawRng rng{RandomSeed{3}};
  for (int i = 0; i < 20; ++i) {
    const auto value = sampler.Draw(rng, work);
    ASSERT_TRUE(value.has_value());
    EXPECT_TRUE(ValuesOf(c, {condition}, *value).front());
  }
}

// A draw of some of the inputs is uniform over the values of those inputs
// that the rest can complete, not over whole assignments (LRM 18.5.9's
// ordered draw): of `s -> d == 0` with s drawn alone, s is 1 half the time.
TEST(ConstraintSamplerTest, AProjectedDrawWeighsEachValueOfWhatIsDrawn) {
  ConstraintCircuit c;
  const CircuitBits s = Inputs(c, 1);
  const CircuitBits d = Inputs(c, 8);
  const CircuitLiteral condition =
      c.Or(s[0].Negated(), c.Equal(d, ConstantOf(0, 8)));
  const std::array<std::uint32_t, 1> s_input{0};
  for (const std::size_t budget : {kRoomy, kCramped}) {
    SCOPED_TRACE("budget " + std::to_string(budget));
    RandomizeWork work = EndlessWork(budget);
    const ConstraintSampler sampler = SamplerOf(c, condition, s_input, work);
    DrawRng rng{RandomSeed{5}};
    int ones = 0;
    constexpr int kDraws = 4000;
    for (int i = 0; i < kDraws; ++i) {
      const auto value = sampler.Draw(rng, work);
      ASSERT_TRUE(value.has_value());
      ones += (*value)[0] ? 1 : 0;
    }
    EXPECT_GT(ones, 1800);
    EXPECT_LT(ones, 2200);
  }
}

// A drawn bit computed from a value the draw does not decide is still weighed
// as a value of its own: of `s == (d == 0)`, directly or through another bit
// the draw does not decide, s is 1 half the time.
TEST(ConstraintSamplerTest, AProjectedDrawWeighsABitTheRestComputes) {
  ConstraintCircuit c;
  const CircuitLiteral s = c.Input();
  const CircuitLiteral between = c.Input();
  const CircuitBits d = Inputs(c, 8);
  const CircuitLiteral zero = c.Equal(d, ConstantOf(0, 8));
  const std::array conditions{
      c.Xor(s, zero).Negated(),
      c.And(c.Xor(s, between).Negated(), c.Xor(between, zero).Negated())};
  const std::array<std::uint32_t, 1> s_input{0};
  for (const std::size_t budget : {kRoomy, kCramped}) {
    SCOPED_TRACE("budget " + std::to_string(budget));
    for (const CircuitLiteral condition : conditions) {
      RandomizeWork work = EndlessWork(budget);
      const ConstraintSampler sampler = SamplerOf(c, condition, s_input, work);
      DrawRng rng{RandomSeed{5}};
      int ones = 0;
      constexpr int kDraws = 4000;
      for (int i = 0; i < kDraws; ++i) {
        const auto value = sampler.Draw(rng, work);
        ASSERT_TRUE(value.has_value());
        ones += (*value)[0] ? 1 : 0;
      }
      EXPECT_GT(ones, 1800);
      EXPECT_LT(ones, 2200);
    }
  }
}

// Two values one constraint ties together, each constrained alone as well, are
// drawn within a budget that follows their width and not how many values they
// take, whichever of the constraints is the largest. A diagram of a few times
// that size holds every answer and no other, so none is drawn to be refused.
TEST(ConstraintSamplerTest, TiedWideValuesFitABudgetOfTheirWidth) {
  using Tie = CircuitLiteral (*)(
      ConstraintCircuit&, const CircuitBits&, const CircuitBits&);
  const std::array<Tie, 10> ties{
      [](ConstraintCircuit& c, const CircuitBits& x, const CircuitBits& y) {
        return c.Equal(x, y);
      },
      [](ConstraintCircuit& c, const CircuitBits& x, const CircuitBits& y) {
        return c.Equal(y, c.Add(x, ConstantOf(1, x.size())));
      },
      [](ConstraintCircuit& c, const CircuitBits& x, const CircuitBits& y) {
        return c.Equal(c.And(x, y), ConstantOf(0, x.size()));
      },
      [](ConstraintCircuit& c, const CircuitBits& x, const CircuitBits& y) {
        return c.Equal(
            c.And(x, ConstraintCircuit::Not(y)), ConstantOf(0, x.size()));
      },
      [](ConstraintCircuit& c, const CircuitBits& x, const CircuitBits& y) {
        return c.Equal(y, c.Add(x, Inputs(c, x.size())));
      },
      [](ConstraintCircuit& c, const CircuitBits& x, const CircuitBits& y) {
        const CircuitLiteral guard = c.Input();
        return c.Or(guard, c.Equal(x, y));
      },
      // The low half of the bits tied in pairs, the high half in threes.
      [](ConstraintCircuit& c, const CircuitBits& x, const CircuitBits& y) {
        CircuitLiteral all = kTrueLiteral;
        for (std::size_t i = 0; i < x.size(); ++i) {
          const CircuitLiteral both = c.And(x[i], y[i]);
          all = c.And(
              all,
              (i < x.size() / 2 ? both : c.And(both, c.Input())).Negated());
        }
        return all;
      },
      // Three values, each two next to each other equal where a bit of their
      // own says so, the middle one held in pairs of bits by one of those.
      [](ConstraintCircuit& c, const CircuitBits& x, const CircuitBits& y) {
        const CircuitBits z = Inputs(c, x.size());
        const CircuitLiteral first = c.Input();
        const CircuitLiteral second = c.Input();
        const CircuitLiteral above =
            c.Less(ConstantOf(0x0123'4567, x.size()), x, false);
        CircuitLiteral all = c.And(
            c.And(
                c.Or(first.Negated(), c.Equal(x, y)),
                c.Or(second.Negated(), c.Equal(y, z))),
            c.And(above, c.Equal(z, ConstantOf(0x1230, z.size()))).Negated());
        for (std::size_t i = 0; i < y.size(); i += 2) {
          all = c.And(all, c.And(second, c.And(y[i], y[i + 1])).Negated());
        }
        return all;
      },
      // One value or the next as a bit says, and each four bits of it held off
      // one value where another bit is set.
      [](ConstraintCircuit& c, const CircuitBits& x, const CircuitBits& y) {
        const CircuitLiteral next = c.Input();
        const CircuitLiteral held = c.Input();
        CircuitLiteral all =
            c.Equal(y, c.Select(next, c.Add(x, ConstantOf(1, x.size())), x));
        for (std::size_t i = 0; i < y.size(); i += 4) {
          const CircuitLiteral low = c.And(y[i], y[i + 1]);
          const CircuitLiteral high = c.And(y[i + 2], y[i + 3]);
          all = c.And(all, c.And(held, c.And(low, high)).Negated());
        }
        return all;
      },
      // The same in two parts, the other bit being whether the first value is
      // past a bound.
      [](ConstraintCircuit& c, const CircuitBits& x, const CircuitBits& y) {
        const CircuitLiteral next = c.Input();
        const CircuitLiteral held = c.Input();
        CircuitLiteral all = c.And(
            c.Or(next, c.Equal(y, x)),
            c.Or(
                next.Negated(), c.Equal(y, c.Add(x, ConstantOf(1, x.size())))));
        all = c.And(
            all,
            c.Equal(
                {held}, {c.Less(ConstantOf(0x1234'5678, x.size()), x, false)}));
        for (std::size_t i = 0; i < y.size(); i += 4) {
          const CircuitLiteral low = c.And(y[i], y[i + 1]);
          const CircuitLiteral high = c.And(y[i + 2], y[i + 3]);
          all = c.And(all, c.And(held, c.And(low, high)).Negated());
        }
        return all;
      }};
  for (const std::size_t width : {std::size_t{32}, std::size_t{128}}) {
    SCOPED_TRACE("width " + std::to_string(width));
    const lyra::base::SourceLocationScope written(lyra::test::kWrittenAt);
    for (std::size_t tie = 0; tie < ties.size(); ++tie) {
      SCOPED_TRACE("tie " + std::to_string(tie));
      ConstraintCircuit c;
      const CircuitBits x = Inputs(c, width);
      const CircuitBits y = Inputs(c, width);
      const CircuitLiteral condition =
          c.And(ties.at(tie)(c, x, y), EachBounded(c, x, y));
      const std::vector<std::uint32_t> inputs = AllInputs(c);
      const auto left = IndependentDrawOf(
          c, condition, inputs, DecisionOrderOf(c, condition));
      RandomizeWork building = EndlessWork(width * 4096);
      EXPECT_TRUE(
          ConstraintBdd::Build(
              ScheduledConditionOf(
                  left.circuit, left.condition, left.inputs, left.order)
                  .condition,
              building.NodeBudget(), building)
              .Exact());
      RandomizeWork work(PlanOf(width * 4096), width * 4096 * 32);
      EXPECT_NO_THROW({
        const ConstraintSampler sampler = SamplerOf(c, condition, inputs, work);
        DrawRng rng{RandomSeed{9}};
        for (int i = 0; i < 20; ++i) {
          const auto value = sampler.Draw(rng, work);
          ASSERT_TRUE(value.has_value());
          EXPECT_TRUE(ValuesOf(c, {condition}, *value).front());
        }
      }) << "the whole diagram made "
         << building.Spent() << " nodes";
    }
  }
}

// A run of values each one more than the one before leaves the width of one of
// them to draw, however many there are and in whatever order they are asked.
TEST(ConstraintSamplerTest, ARunOfSumsLeavesOneValueToDraw) {
  constexpr std::size_t kWidth = 16;
  constexpr std::size_t kLength = 8;
  ConstraintCircuit c;
  std::vector<CircuitBits> run;
  for (std::size_t i = 0; i < kLength; ++i) {
    run.push_back(Inputs(c, kWidth));
    // A bit wider, so the sum holds only where it does not pass the greatest.
    run.back().push_back(kFalseLiteral);
  }
  CircuitLiteral condition = kTrueLiteral;
  for (std::size_t i = 1; i < kLength; ++i) {
    condition = c.And(
        condition,
        c.Equal(run[i], c.Add(run[i - 1], ConstantOf(1, kWidth + 1))));
  }
  for (const bool last_first : {false, true}) {
    for (const bool highest_first : {false, true}) {
      SCOPED_TRACE(
          std::string{last_first ? "last" : "first"} + " value first, " +
          (highest_first ? "highest" : "lowest") + " bit first");
      std::vector<std::uint32_t> asked;
      for (std::size_t i = 0; i < kLength; ++i) {
        const CircuitBits& value = run[last_first ? kLength - 1 - i : i];
        for (std::size_t j = 0; j < kWidth; ++j) {
          asked.push_back(
              c.InputIndex(value[highest_first ? kWidth - 1 - j : j].Node()));
        }
      }
      EXPECT_EQ(
          IndependentDrawOf(c, condition, asked, DecisionOrderOf(c, condition))
              .inputs.size(),
          kWidth);
    }
  }
}

// A value the condition computes is not drawn, however much deeper than it the
// relations of what it is computed from lie.
TEST(ConstraintSamplerTest, AComputedValueIsNotDrawn) {
  constexpr std::size_t kWidth = 16;
  ConstraintCircuit c;
  const CircuitBits masked = Inputs(c, kWidth);
  const CircuitBits next = Inputs(c, kWidth);
  const CircuitBits value = Inputs(c, kWidth);
  const CircuitBits mask = Inputs(c, kWidth);
  const CircuitLiteral condition = c.And(
      c.Equal(masked, c.And(value, mask)),
      c.Equal(next, c.Add(value, ConstantOf(1, kWidth))));
  EXPECT_EQ(
      IndependentDrawOf(
          c, condition, AllInputs(c), DecisionOrderOf(c, condition))
          .inputs.size(),
      2 * kWidth);
}

// A bit that says whether a product is large, and holds another value to a few
// of many, is drawn though no diagram of the product fits.
TEST(ConstraintSamplerTest, WhatAProductGuardsIsDrawn) {
  constexpr std::size_t kWidth = 20;
  ConstraintCircuit c;
  const CircuitBits x = Inputs(c, kWidth);
  const CircuitBits y = Inputs(c, kWidth);
  const CircuitBits guarded = Inputs(c, kWidth);
  const CircuitLiteral large = c.Input();
  const CircuitLiteral condition = c.And(
      c.Equal({large}, {c.Mul(x, y).back()}),
      c.And(
          c.Or(large.Negated(), c.Equal(guarded, ConstantOf(5, kWidth))),
          c.Or(large, c.Less(guarded, ConstantOf(3, kWidth), false))));
  const lyra::base::SourceLocationScope written(lyra::test::kWrittenAt);
  RandomizeWork work(PlanOf(1U << 14U), 1U << 25U);
  const ConstraintSampler sampler = SamplerOf(c, condition, AllInputs(c), work);
  DrawRng rng{RandomSeed{9}};
  for (int i = 0; i < 20; ++i) {
    const auto value = sampler.Draw(rng, work);
    ASSERT_TRUE(value.has_value());
    EXPECT_TRUE(ValuesOf(c, {condition}, *value).front());
  }
}

// Two products that are one once two values are equal, one of them asked to
// hold and the other not.
TEST(ConstraintSamplerTest, AContradictionOnlyEqualValuesShowHasNoDraw) {
  constexpr std::size_t kWidth = 32;
  ConstraintCircuit c;
  const CircuitBits x = Inputs(c, kWidth);
  const CircuitBits y = Inputs(c, kWidth);
  const CircuitBits same = Inputs(c, kWidth);
  const CircuitBits other = Inputs(c, kWidth);
  const CircuitLiteral condition = c.And(
      c.And(c.Equal(y, same), c.Mul(x, y).back()),
      c.And(
          c.Equal(c.Xor(x, other), y).Negated(),
          c.Mul(x, same).back().Negated()));
  RandomizeWork work = EndlessWork(1U << 16U);
  const ConstraintSampler sampler = SamplerOf(c, condition, AllInputs(c), work);
  DrawRng rng{RandomSeed{9}};
  EXPECT_FALSE(sampler.Draw(rng, work).has_value());
}

// A count is of the values of the inputs asked about that the rest can
// complete, whether they are held in a diagram or listed, and there is none
// where they are too many for either.
TEST(ConstraintSamplerTest, ACountIsOfTheValuesTheRestCanComplete) {
  ConstraintCircuit c;
  const CircuitBits x = Inputs(c, 6);
  const CircuitBits y = Inputs(c, 6);
  const std::vector<std::uint32_t> inputs = AllInputs(c);
  const std::span<const std::uint32_t> x_inputs(inputs.data(), 6);
  // x is below 40 and y is what is left of 40, so each x has one y.
  const CircuitLiteral few = c.And(
      c.Less(x, ConstantOf(40, 6), false),
      c.Equal(c.Add(x, y), ConstantOf(40, 6)));
  // 2560 of the 4096 pairs.
  const CircuitLiteral many = c.Less(c.Add(x, y), ConstantOf(40, 6), false);
  const CircuitLiteral of_x_alone = c.Less(x, ConstantOf(40, 6), false);
  RandomizeWork roomy = EndlessWork(kRoomy);
  RandomizeWork cramped = EndlessWork(kCramped);
  for (RandomizeWork* const work : {&roomy, &cramped}) {
    SCOPED_TRACE("budget " + std::to_string(work->NodeBudget()));
    EXPECT_EQ(SamplerOf(c, few, inputs, *work).Count(), Natural{40});
    EXPECT_EQ(SamplerOf(c, few, x_inputs, *work).Count(), Natural{40});
    // An input the condition does not read takes either value.
    EXPECT_EQ(
        SamplerOf(c, of_x_alone, inputs, *work).Count(),
        Natural{40}.ShiftedLeft(6));
    EXPECT_EQ(SamplerOf(c, kFalseLiteral, inputs, *work).Count(), Natural{});
  }
  EXPECT_EQ(SamplerOf(c, many, inputs, roomy).Count(), Natural{2560});
  EXPECT_EQ(SamplerOf(c, many, inputs, cramped).Count(), std::nullopt);
}

// A diagram costs what is made while it is built, not the most of it needed at
// once. Each of these pairs asks that a product be the same in either order,
// which it always is, so nothing made for one is needed for the next, and a
// budget that holds one pair with room to spare does not hold eight.
TEST(ConstraintSamplerTest, ABudgetIsOfTheNodesMade) {
  constexpr std::size_t kWidth = 8;
  constexpr std::size_t kNodes = 65536;
  const auto counted = [&](std::size_t pairs, RandomizeWork& work) {
    ConstraintCircuit c;
    CircuitLiteral condition = kTrueLiteral;
    for (std::size_t pair = 0; pair < pairs; ++pair) {
      const CircuitBits x = Inputs(c, kWidth);
      const CircuitBits y = Inputs(c, kWidth);
      condition = c.And(condition, c.Equal(c.Mul(x, y), c.Mul(y, x)));
    }
    const auto whole = ConstraintSampler::OfOneDiagram(
        c, condition, AllInputs(c), work.NodeBudget(), work);
    return whole.has_value() ? whole->Count() : std::nullopt;
  };
  RandomizeWork one = EndlessWork(kNodes);
  EXPECT_EQ(counted(1, one), Natural{1}.ShiftedLeft(2 * kWidth));
  RandomizeWork roomy = EndlessWork(kRoomy * 16);
  EXPECT_EQ(counted(8, roomy), Natural{1}.ShiftedLeft(2 * kWidth * 8));
  RandomizeWork limited = EndlessWork(kNodes);
  EXPECT_EQ(counted(8, limited), std::nullopt);
  // What was made is spent whether or not it fitted, and little past the
  // budget is.
  EXPECT_GE(limited.Spent(), kNodes / 2);
  EXPECT_LE(limited.Spent(), kNodes * 2);
}

// A build stops within the step that passes the budget, wherever in it that
// falls, rather than once the step has made all it would.
TEST(ConstraintSamplerTest, ABuildStopsWhereItPassesTheBudget) {
  constexpr std::size_t kWidth = 13;
  // The package takes memory for about a thousand nodes at a time.
  constexpr std::size_t kNodesAtATime = 2048;
  ConstraintCircuit c;
  const CircuitBits x = Inputs(c, kWidth);
  const std::vector<std::uint32_t> drawn = AllInputs(c);
  const CircuitBits y = Inputs(c, kWidth);
  const CircuitLiteral condition = c.Less(c.Xor(c.Mul(y, y), x), y, false);
  const auto made_within = [&](std::size_t nodes) {
    RandomizeWork work = EndlessWork(nodes);
    std::ignore =
        ConstraintSampler::OfOneDiagram(c, condition, drawn, nodes, work);
    return work.Spent();
  };
  const std::size_t whole = made_within(kRoomy * 64);
  ASSERT_GT(whole, 20 * kNodesAtATime);
  for (std::size_t twentieths = 1; twentieths < 20; ++twentieths) {
    const std::size_t nodes = whole * twentieths / 20;
    EXPECT_LE(made_within(nodes), nodes + kNodesAtATime)
        << nodes << " of " << whole;
  }
}

// Where every input is drawn, a value drawn from the constraints that fit is
// checked by working the condition out, which costs a draw little more than its
// gates.
TEST(ConstraintSamplerTest, ACheckOfAWholeValueCostsItsGates) {
  constexpr std::size_t kWidth = 32;
  constexpr int kDraws = 1000;
  ConstraintCircuit c;
  const CircuitBits x = Inputs(c, kWidth);
  const CircuitBits y = Inputs(c, kWidth);
  // One value in two is kept.
  const CircuitLiteral condition = c.Mul(x, y)[kWidth - 1];
  RandomizeWork work = EndlessWork(1024);
  const ConstraintSampler sampler = SamplerOf(c, condition, AllInputs(c), work);
  ASSERT_EQ(sampler.Count(), std::nullopt);
  const std::size_t before = work.Spent();
  DrawRng rng{RandomSeed{12}};
  for (int i = 0; i < kDraws; ++i) {
    const auto value = sampler.Draw(rng, work);
    ASSERT_TRUE(value.has_value());
    ASSERT_TRUE(ValuesOf(c, {condition}, *value).front());
  }
  EXPECT_LT(work.Spent() - before, kDraws * std::size_t{c.NodeCount()} / 8);
}

// Of values that hold too rarely for a draw to be seen to be kept there is no
// sampler, which is known after a small part of the work a call may do.
TEST(ConstraintSamplerTest, ValuesTooRareToBeKeptHaveNoSampler) {
  constexpr std::size_t kWidth = 32;
  ConstraintCircuit c;
  const CircuitBits x = Inputs(c, kWidth);
  const CircuitBits y = Inputs(c, kWidth);
  const CircuitLiteral condition = c.Equal(c.Mul(x, y), ConstantOf(36, kWidth));
  RandomizeWork work = EndlessWork(1024);
  EXPECT_FALSE(
      ConstraintSampler::Of(c, condition, AllInputs(c), PlanOf(1024), work)
          .has_value());
  EXPECT_LT(work.Spent(), std::size_t{1} << 22U);
}

// Draws stop once the work left is done, and never say that nothing makes the
// condition true.
TEST(ConstraintSamplerTest, ADrawPastTheWorkLeftStops) {
  const lyra::base::SourceLocationScope written(lyra::test::kWrittenAt);
  constexpr std::size_t kWidth = 32;
  ConstraintCircuit c;
  const CircuitBits x = Inputs(c, kWidth);
  const CircuitBits y = Inputs(c, kWidth);
  const CircuitLiteral condition = c.Mul(x, y)[kWidth - 1];
  RandomizeWork building = EndlessWork(1024);
  const ConstraintSampler sampler =
      SamplerOf(c, condition, AllInputs(c), building);
  RandomizeWork work(PlanOf(1024), 1000);
  DrawRng rng{RandomSeed{13}};
  EXPECT_THROW(
      {
        for (int i = 0; i < 10000; ++i) {
          ASSERT_TRUE(sampler.Draw(rng, work).has_value());
        }
      },
      lyra::SimulationError);
}

// Nothing satisfies a contradiction, whether its diagram fits or not.
TEST(ConstraintSamplerTest, AContradictionHasNoDraw) {
  ConstraintCircuit c;
  const CircuitBits x = Inputs(c, 6);
  const CircuitLiteral condition = c.And(
      c.Less(x, ConstantOf(3, 6), false), c.Less(ConstantOf(40, 6), x, false));
  const std::vector<std::uint32_t> inputs = AllInputs(c);
  DrawRng rng{RandomSeed{2}};
  for (const std::size_t budget : {kRoomy, kCramped}) {
    RandomizeWork work = EndlessWork(budget);
    const ConstraintSampler sampler = SamplerOf(c, condition, inputs, work);
    EXPECT_FALSE(sampler.Draw(rng, work).has_value());
  }
}

// What is asked together with the requirements holds for that question alone,
// and what is required holds from then on, whatever was asked before it and
// whichever gates are made in between.
TEST(ConstraintSatTest, ARequirementStaysAndAQuestionDoesNot) {
  ConstraintCircuit c;
  const CircuitBits x = Inputs(c, 6);
  const CircuitBits y = Inputs(c, 6);
  RandomizeWork work = EndlessWork(kRoomy);
  ConstraintSat sat(c, work);
  const auto is = [&](const CircuitBits& bits, std::uint64_t value) {
    return c.Equal(bits, ConstantOf(value, 6));
  };
  const auto may = [&](CircuitLiteral more) {
    return sat.Satisfiable(std::array{more});
  };
  EXPECT_TRUE(sat.Satisfiable({}));
  sat.Require(c.Less(x, ConstantOf(3, 6), false));
  EXPECT_TRUE(may(is(x, 2)));
  EXPECT_TRUE(may(is(x, 1)));
  EXPECT_FALSE(may(is(x, 3)));
  EXPECT_FALSE(sat.Satisfiable(std::array{is(x, 1), is(x, 2)}));
  EXPECT_FALSE(may(kFalseLiteral));
  sat.Require(c.Equal(c.Add(x, y), ConstantOf(40, 6)));
  EXPECT_TRUE(may(is(y, 38)));
  EXPECT_FALSE(may(is(y, 37)));
  sat.Require(is(x, 0));
  EXPECT_TRUE(may(is(y, 40)));
  EXPECT_FALSE(may(is(y, 38)));
  sat.Require(is(y, 38));
  EXPECT_FALSE(sat.Satisfiable({}));
}

// Every value the requirements allow is listed where there are no more than
// the limit, and none where there are more. At most one bit of the first
// condition is set, so from the value of none set each bit can change alone
// and no two together: many bits that can change are not many values.
TEST(ConstraintSatTest, EveryAnswerIsListedUpToTheLimit) {
  constexpr std::size_t kWidth = 24;
  ConstraintCircuit c;
  const CircuitBits x = Inputs(c, kWidth);
  CircuitLiteral at_most_one = kFalseLiteral.Negated();
  for (std::size_t i = 0; i < kWidth; ++i) {
    for (std::size_t j = 0; j < i; ++j) {
      at_most_one = c.And(at_most_one, c.And(x[i], x[j]).Negated());
    }
  }
  const CircuitLiteral low = c.Less(x, ConstantOf(kWidth + 1, kWidth), false);
  const std::vector<std::uint32_t> inputs = AllInputs(c);
  RandomizeWork work = EndlessWork(kRoomy);
  for (const CircuitLiteral condition : {at_most_one, low}) {
    const auto answers = [&](std::size_t limit) {
      ConstraintSat sat(c, work);
      sat.Require(condition);
      return std::move(sat).Answers(inputs, limit, work.Left());
    };
    const auto all = answers(kWidth + 1);
    ASSERT_TRUE(all.has_value());
    EXPECT_EQ(all->size(), kWidth + 1);
    for (const std::vector<bool>& answer : *all) {
      EXPECT_TRUE(ValuesOf(c, {condition}, answer).front());
    }
    EXPECT_FALSE(answers(kWidth).has_value());
  }
  // Nothing required leaves every bit free.
  EXPECT_FALSE(
      ConstraintSat(c, work).Answers(inputs, 1024, work.Left()).has_value());
}

// That values are far more than the limit is found out from a few of them, and
// not by listing as many as the limit first: raising the limit a hundred times
// hardly takes more work.
TEST(ConstraintSatTest, ManyAnswersAreKnownFromAFew) {
  ConstraintCircuit c;
  const CircuitBits x = Inputs(c, 32);
  const CircuitBits y = Inputs(c, 32);
  const CircuitLiteral condition = c.Less(x, y, false);
  const auto spent_with = [&](std::size_t limit) {
    RandomizeWork work = EndlessWork(kRoomy);
    ConstraintSat sat(c, work);
    sat.Require(condition);
    EXPECT_FALSE(
        std::move(sat).Answers(AllInputs(c), limit, work.Left()).has_value());
    return work.Spent();
  };
  EXPECT_LT(spent_with(1600), 2 * spent_with(16));
}

// What is listed of conditions of any shape is what trying every value finds:
// gates over random earlier wires, two of them required, and the values asked
// for of the first six inputs alone, which the other two may complete either
// way.
TEST(ConstraintSatTest, TheAnswersOfARandomConditionAreThoseTryingEachFinds) {
  constexpr std::size_t kAsked = 6;
  constexpr std::size_t kInputs = 8;
  DrawRng rng{RandomSeed{11}};
  std::size_t satisfiable = 0;
  for (int round = 0; round < 400; ++round) {
    SCOPED_TRACE(round);
    ConstraintCircuit c;
    CircuitBits wires = Inputs(c, kInputs);
    const auto any_wire = [&] {
      const CircuitLiteral wire = wires[DrawBelow(rng, wires.size())];
      return DrawBelow(rng, 2) != 0 ? wire.Negated() : wire;
    };
    const std::uint64_t gates = 4 + DrawBelow(rng, 24);
    for (std::uint64_t gate = 0; gate < gates; ++gate) {
      const CircuitLiteral left = any_wire();
      wires.push_back(c.And(left, any_wire()));
    }
    const CircuitBits required{any_wire(), any_wire()};

    std::set<std::vector<bool>> expected;
    for (std::uint64_t value = 0; value < (1U << kInputs); ++value) {
      std::vector<bool> inputs;
      for (std::size_t i = 0; i < kInputs; ++i) {
        inputs.push_back(((value >> i) & 1U) != 0);
      }
      const std::vector<bool> held = ValuesOf(c, required, inputs);
      if (std::ranges::all_of(held, std::identity{})) {
        inputs.resize(kAsked);
        expected.insert(inputs);
      }
    }
    satisfiable += expected.empty() ? 0 : 1;

    std::vector<std::uint32_t> asked = AllInputs(c);
    asked.resize(kAsked);
    RandomizeWork work = EndlessWork(kRoomy);
    const auto answers = [&](std::size_t limit) {
      ConstraintSat sat(c, work);
      for (const CircuitLiteral condition : required) {
        sat.Require(condition);
      }
      return std::move(sat).Answers(asked, limit, work.Left());
    };
    const auto all = answers(expected.size());
    ASSERT_TRUE(all.has_value());
    EXPECT_TRUE(std::ranges::equal(*all, expected));
    if (!expected.empty()) {
      EXPECT_FALSE(answers(expected.size() - 1).has_value());
    }
  }
  EXPECT_GT(satisfiable, 200U);
}

}  // namespace
