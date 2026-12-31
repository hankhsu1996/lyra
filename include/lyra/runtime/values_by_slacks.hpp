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
#include "lyra/runtime/relation_tree.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/term_facts.hpp"
#include "lyra/runtime/ways_by_number.hpp"

namespace lyra::runtime {

// Values relations of two of them keep within a distance of each other and one
// sum ties once more, which no tree of relations is. Each is told by the one
// before it, the least distance the two may lie apart, and a slack: how much
// further apart they are (as linear programming makes an inequality an
// equation). Any slacks within their ranges meet every distance, so the sum is
// all that ties them, each counting as often as the values past it do.
//
// Values that all differ and that the sum adds alike are told so in increasing
// order, each more than the one before, and then put in any order.
//
// Only a value's own numbers do slacks not tell, so a draw is one of values
// that may be none of theirs, and only those that are not are solutions.
class ValuesBySlacks {
 public:
  // The values of `component` where a sum of it and the distances that tie its
  // values hold, all of them told apart; none where it has no such sum beside
  // such ties, or where `budget`, which is left less what it took, does not
  // allow counting them.
  [[nodiscard]] static auto Of(
      const ConstraintTerms& terms, TermFacts& facts,
      const Component& component, CountingBudget& budget)
      -> std::optional<ValuesBySlacks>;

  // How many there are, with those some value of which is none of its numbers.
  [[nodiscard]] auto Count() const -> const Natural& {
    return count_;
  }
  // Whether each relation of the component holds however they are drawn, as far
  // as that is known.
  [[nodiscard]] auto RelationsThatHold() const -> const std::vector<bool>& {
    return holding_;
  }
  struct OneDraw {
    // Whether each value is one it may be.
    bool is_in_domains = false;
    // How many words were gone through for it.
    std::size_t words = 0;
  };
  // Adds the number of each value to `drawn` where each is one it may be, any
  // numbers as likely as any others.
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
      RelationTree slacks, std::vector<bool> holding);

  // Each after the one it is told by.
  std::vector<Value> values_;
  // The places of values told in increasing order that stand in any.
  std::vector<std::vector<std::size_t>> in_turn_;
  // The slacks other than zero, each named by the place of its value.
  RelationTree slacks_;
  std::vector<bool> holding_;
  Natural count_;
};

}  // namespace lyra::runtime
