#pragma once

#include <cstddef>
#include <cstdint>
#include <deque>
#include <optional>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/runtime/constraint_component.hpp"
#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/integer_range.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/term_facts.hpp"
#include "lyra/runtime/value_set.hpp"
#include "lyra/runtime/ways_by_number.hpp"

namespace lyra::runtime {

// The solutions of values tied by linear relations no way around leads back
// to: a tree, each relation joining the values it reads. Seen from one relation
// everything past a value depends on that value alone, so how many ways there
// are past it for each number it may be is worked out from the far ends of the
// tree in (counting by variable elimination along a tree; Dechter, Artificial
// Intelligence 113, 1999), and a solution is drawn from the near end out.
class RelationTree {
 public:
  // Its steps point into what it holds, which a move leaves in place.
  RelationTree(RelationTree&&) = default;
  auto operator=(RelationTree&&) -> RelationTree& = default;
  RelationTree(const RelationTree&) = delete;
  auto operator=(const RelationTree&) -> RelationTree& = delete;
  ~RelationTree() = default;

  // The solutions of `component`, told apart by the values `asked` names by
  // their places; none where a relation is not linear, where they make no tree,
  // where from each relation outwards some relation leads on by two values or
  // by one that counts more than once, where a value not asked for lies between
  // others, or where `budget`, which is left less what it took, does not allow
  // it.
  [[nodiscard]] static auto Of(
      const ConstraintTerms& terms, TermFacts& facts,
      const Component& component, const std::vector<bool>& asked,
      CountingBudget& budget) -> std::optional<RelationTree>;

  [[nodiscard]] auto Count() const -> const Natural& {
    return count_;
  }
  // Adds the number of each value asked for to `drawn`, each solution as likely
  // as any other, where there is one.
  void Draw(
      DrawRng& rng, std::vector<std::pair<LeafId, std::uint64_t>>& drawn) const;
  [[nodiscard]] auto HeldBytes() const -> std::size_t;

 private:
  class Builder;

  RelationTree() = default;

  // How the number of a step's value is read off the number taken from its
  // windows: it is that number; it is how far on that lies, over what the value
  // is times; or it is any of the numbers of the window it was taken from.
  struct NumberItself {};
  struct DifferenceOver {
    Integer coefficient = 0;
  };
  struct AnyOf {
    std::vector<ValueSet> numbers;
  };
  // One value of a relation taken out of its sum, what is left of the sum
  // choosing the windows its number is taken from.
  struct Step {
    WaysInWindows ways;
    LeafId leaf;
    std::uint32_t width = 0;
    std::variant<NumberItself, DifferenceOver, AnyOf> number;
    // The steps the number taken decides, whose ways are what it has.
    std::vector<std::size_t> next;
  };

  Natural count_{1};
  // What the steps take their numbers from, at places that stay.
  std::deque<WaysByNumber> functions_;
  std::vector<Step> steps_;
  // The first step of each tree, which the number zero decides.
  std::vector<std::size_t> roots_;
  // The values no relation ties to another.
  std::vector<std::pair<LeafId, ValueSet>> free_;
};

}  // namespace lyra::runtime
