#pragma once

#include <cstddef>
#include <cstdint>
#include <optional>
#include <utility>
#include <vector>

#include "lyra/runtime/constraint_component.hpp"
#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/integer_range.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/sum_by_blocks.hpp"
#include "lyra/runtime/sums_and_distances.hpp"
#include "lyra/runtime/ways_by_number.hpp"

namespace lyra::runtime {

// Values one sum ties, some of which relations of two of them may keep within a
// distance of each other as well. Each is told by the one before it, the least
// distance the two may lie apart, and a slack: how much further apart they are
// (as linear programming makes an inequality an equation). Any slacks within
// their ranges meet every distance, so the sum is all that ties them, each
// counting as often as the values past it do.
//
// Values that all differ and that the sum adds alike are told so in increasing
// order, each more than the one before, and then put in any order.
//
// Slacks do not tell a value's own numbers, and a sum too large to count is
// drawn from more than its solutions, so a draw may be no solution.
class ValuesBySlacks {
 public:
  // The values of `component` where one of the sums `relations` says of it and
  // the distances that tie its values hold, all of them told apart; none where
  // it has no such sum, or where `budget`, which is left less what it took,
  // does not allow counting them.
  [[nodiscard]] static auto Of(
      const Component& component, const SumsAndDistances& relations,
      CountingBudget& budget) -> std::optional<ValuesBySlacks>;

  // How many lists a draw is one of, with those that are no solution.
  [[nodiscard]] auto Count() const -> const Natural& {
    return count_;
  }
  // Whether the sum holds however they are drawn, so that no larger budget
  // would leave a draw more likely to be a solution.
  [[nodiscard]] auto IsSumExact() const -> bool {
    return slacks_.IsExact();
  }
  // Whether each relation of the component holds however they are drawn, as far
  // as that is known.
  [[nodiscard]] auto RelationsThatHold() const -> const std::vector<bool>& {
    return holding_;
  }
  struct OneDraw {
    // Whether the sum holds and each value is one it may be, which leaves the
    // relations not known to hold to check.
    bool is_solution = false;
    // How many words were gone through for it.
    std::size_t words = 0;
  };
  // One list, each as likely as any other. Adds the number of each value to
  // `drawn` where it is a solution.
  auto DrawOnce(
      DrawRng& rng, std::vector<std::pair<LeafId, std::uint64_t>>& drawn) const
      -> OneDraw;
  [[nodiscard]] auto HeldBytes() const -> std::size_t;

 private:
  class Builder;

  struct Value {
    LeafId leaf;
    std::uint32_t width = 0;
    // The value before it that tells it, by its place; none where zero does.
    std::optional<std::size_t> from;
    // How far past that it lies where it has no slack.
    Integer plus = 0;
    // How much further each number more of its slack puts it.
    Integer stride = 1;
    // What it may be.
    std::vector<IntegerRange> integers;
  };

  ValuesBySlacks(
      std::vector<Value> values, std::vector<std::vector<std::size_t>> in_turn,
      SumByBlocks slacks, std::vector<bool> holding);

  // Each after the one it is told by.
  std::vector<Value> values_;
  // The places of values told in increasing order that stand in any.
  std::vector<std::vector<std::size_t>> in_turn_;
  // The slack of each value.
  SumByBlocks slacks_;
  std::vector<bool> holding_;
  Natural count_;
};

}  // namespace lyra::runtime
