#pragma once

#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <utility>
#include <vector>

#include "lyra/runtime/constraint_component.hpp"
#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/exact_chance.hpp"
#include "lyra/runtime/integer_range.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/relation_tree.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/term_facts.hpp"
#include "lyra/runtime/ways_by_number.hpp"

namespace lyra::runtime {

// Values several sums have limits on, which orders and other values tie as
// well. No sum is counted: a list is drawn the less often the more it adds to
// each, by a weight that is a power of what it adds, and then kept the more
// often the more it adds, so that every solution is as likely as any other. A
// weight of a sum is a product of one for each value, which leaves the values
// as they are without the sum, so a further sum costs no more than its weights.
// Each sum's weight is the one with which lists come to its limit on average
// (a Boltzmann sampler with its parameters tuned; Bendkowski, Bodini and
// Dovgal, "Tuning as convex optimisation", 2021).
//
// Values that each lie at least so far past the one before are counted as
// numbers that never fall, by blocks of numbers and how many of the values each
// block has, and so are values that all differ, which then stand in any order.
// What hangs from one value alone is how many ways its number has.
//
// Counts are doubles, each rounded up. What a draw's chance was is known
// exactly however they were rounded, and that is what decides whether it is
// kept.
class WeighedTotals {
 public:
  // Values that are one number each, and what is left to solve beside them.
  struct Case {
    std::vector<std::pair<LeafId, std::uint64_t>> fixed;
    Component component;
  };
  // The solutions of `cases`, no two of which have one in common, where the
  // sums and orders of each hold; none where there is no solution, some value
  // is tied otherwise than this counts, or `budget`, which is left less what it
  // took, does not allow it.
  [[nodiscard]] static auto Of(
      const ConstraintTerms& terms, TermFacts& facts,
      std::span<const Case> cases, CountingBudget& budget)
      -> std::optional<WeighedTotals>;

  // About how many lists a draw is one of, with those that are no solution.
  [[nodiscard]] auto Count() const -> const Natural& {
    return count_;
  }
  // Whether a larger budget would leave a draw no more likely to be kept.
  [[nodiscard]] auto IsAsFineAsCanBe() const -> bool {
    return is_as_fine_as_can_be_;
  }
  // By the cases that have a solution and the relations of each, whether it
  // holds however they are drawn.
  [[nodiscard]] auto RelationsThatHold() const
      -> const std::vector<std::vector<bool>>& {
    return holding_;
  }
  struct OneDraw {
    // Whether it is kept, which leaves the relations not known to hold to
    // check.
    bool is_solution = false;
    // How many words were gone through for it.
    std::size_t words = 0;
  };
  // One list. Adds the number of each value to `drawn` where it is a solution,
  // each of which is as likely as any other.
  auto DrawOnce(
      DrawRng& rng, std::vector<std::pair<LeafId, std::uint64_t>>& drawn) const
      -> OneDraw;
  [[nodiscard]] auto HeldBytes() const -> std::size_t;

 private:
  class Builder;

  struct Value {
    LeafId leaf;
    std::uint32_t width = 0;
    // What it may be, over each range of which what hangs from it has its ways
    // by one rule.
    std::vector<IntegerRange> integers;
    // What hangs from it; none where nothing does.
    std::optional<RelationTree> past;
  };
  struct Sum {
    // By the values.
    std::vector<Integer> coefficients;
    std::vector<IntegerRange> sums;
  };
  struct Block {
    Integer low = 0;
    Integer size = 1;
  };
  // Values each told by a number that is never less than the last one's.
  struct Line {
    // By their places.
    std::vector<std::size_t> values;
    // Whether they are put in any order once they are drawn.
    bool in_any_order = false;
    // By how the values stand here, what each is where its number is zero.
    std::vector<Integer> at_zero;
    // How much further each number more puts a value.
    Integer stride = 1;
    // In increasing order.
    std::vector<Block> blocks;
    // By the values, the weight of each block.
    std::vector<double> weights;
    // By the blocks and one more, for how many values are told already, zero
    // to all of them, the weights of the ways to tell the others by numbers of
    // that block and those after it.
    std::vector<double> ways;

    [[nodiscard]] auto WaysFrom(std::size_t block, std::size_t told) const
        -> double {
      return ways[(block * (values.size() + 1)) + told];
    }
    // The weights of telling one more value by `block`, up to two more and so
    // on, after `told`, starting with none.
    [[nodiscard]] auto WaysToFill(std::size_t block, std::size_t told) const
        -> std::vector<double>;
  };
  struct Problem {
    std::vector<std::pair<LeafId, std::uint64_t>> fixed;
    std::vector<Value> values;
    std::vector<Sum> sums;
    std::vector<Line> lines;
  };

  WeighedTotals() = default;

  // Draws a number for each value of `line` into `integers`, making `kept` as
  // much more as they were less likely; false where one is none of its value's.
  static auto DrawLine(
      const Line& line, std::span<const Value> values, DrawRng& rng,
      std::span<Integer> integers, ExactChance& kept, std::size_t& words)
      -> bool;

  std::vector<Problem> problems_;
  // By the problems, how many lists a draw is one of up to there, no fewer than
  // there are, in units of a power of two.
  std::vector<double> lists_;
  std::int64_t unit_ = 0;
  std::vector<std::vector<bool>> holding_;
  bool is_as_fine_as_can_be_ = true;
  Natural count_;
};

}  // namespace lyra::runtime
