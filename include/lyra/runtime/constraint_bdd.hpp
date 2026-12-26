#pragma once

#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <utility>
#include <vector>

#include "lyra/runtime/constraint_circuit.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/randomize_work.hpp"
#include "lyra/runtime/rng.hpp"

namespace lyra::runtime {

// A condition of a constraint circuit as a draw of some of its inputs sees
// it, numbered by itself alone: its inputs, then each gate in the order the
// walks from its conjuncts finish it. The condition is the conjunction of its
// conjuncts, the parts its top-level ANDs join, two bits stated equal or unlike
// being one part.
struct NumberedCondition {
  // Whether the draw decides each input, in the inputs' order; one it does
  // not is summed out of the diagram. The drawn bits the condition does not
  // read come after those it reads.
  std::vector<bool> drawn;
  // The two inputs of each gate in turn, each a literal over the numbering: 0
  // for false, then the inputs and the gates, doubled and plus one where
  // negated.
  std::vector<std::uint32_t> words;
  // The conjuncts, each a literal over the numbering.
  std::vector<std::uint32_t> conjuncts;

  // The two literals the gate numbered `node` reads.
  [[nodiscard]] auto FaninOf(std::uint32_t node) const
      -> std::pair<std::uint32_t, std::uint32_t> {
    const std::size_t gate = node - 1 - drawn.size();
    return {words[2 * gate], words[(2 * gate) + 1]};
  }
};

// A draw's condition, and where each bit the draw asked for lies among the
// drawn bits of it, in the order the draw asked.
struct NumberedDraw {
  NumberedCondition condition;
  std::vector<std::uint32_t> level_of_drawn;
};

// `condition` as a draw of `drawn` sees it, laid out for building its diagram:
// its inputs as `order` lists them, which holds every one it reads, and its
// conjuncts in the order they are joined.
[[nodiscard]] auto ScheduledConditionOf(
    const ConstraintCircuit& circuit, CircuitLiteral condition,
    std::span<const std::uint32_t> drawn, std::span<const std::uint32_t> order)
    -> NumberedDraw;

// Every value of the drawn bits of a condition that some value of its other
// inputs makes true, as a reduced ordered binary decision diagram deciding
// the inputs in their order, with how many such values lie below each
// node. A value drawn by walking down with each branch taken in proportion to
// what it holds is drawn uniformly among all of them (Grosse, Ebendt and
// Drechsler, GLSVLSI 2007, section 3.2), and since the diagram of a function
// in a fixed order is unique, so is what a draw returns from a given
// generator. Built once, it is never changed, so any number of draws may read
// it at once.
//
// Where the whole condition does not fit, the diagram is of the conjuncts
// that do, a part several of them share that does not fit taken to be true or
// false as each value needs, or of every value where summing the other inputs
// out does not fit either. So it holds every value the condition makes true and
// others besides. A value drawn from it and kept only where the whole condition
// holds is drawn uniformly among those the condition makes true (von
// Neumann, 1951).
class ConstraintBdd {
 public:
  // The diagram of `condition`, built by a decision-diagram package (CUDD;
  // Somenzi) that may make `node_budget` nodes in all, those an operation makes
  // and the result no longer holds among them, since what a build costs follows
  // those. Each is spent from `work`. The conjuncts are joined one at a time,
  // as the condition lists them, and one that takes more than half of what may
  // still be made is left out, so what is left out is a property of the
  // condition and the budget alone.
  [[nodiscard]] static auto Build(
      const NumberedCondition& condition, std::size_t node_budget,
      RandomizeWork& work) -> ConstraintBdd {
    return *BuildOf(condition, node_budget, PartPastBudget::kIsLeftOut, work);
  }
  // The diagram of every conjunct of `condition`, or none, as soon as anything
  // would be left out of it.
  [[nodiscard]] static auto BuildWhole(
      const NumberedCondition& condition, std::size_t node_budget,
      RandomizeWork& work) -> std::optional<ConstraintBdd> {
    return BuildOf(condition, node_budget, PartPastBudget::kEndsTheBuild, work);
  }

  // Whether the diagram holds exactly the values the condition makes true,
  // rather than more.
  [[nodiscard]] auto Exact() const -> bool {
    return exact_;
  }
  [[nodiscard]] auto Empty() const -> bool;
  // How many values of the drawn bits the diagram holds.
  [[nodiscard]] auto Count() const -> Natural;
  // The memory the diagram holds.
  [[nodiscard]] auto HeldBytes() const -> std::size_t;

  // One value of every drawn bit, in the inputs' order, uniformly among those
  // the diagram holds. The diagram is not empty.
  [[nodiscard]] auto Draw(DrawRng& rng) const -> std::vector<bool>;

 private:
  // What becomes of a build some part of whose condition passes the budget.
  enum class PartPastBudget : std::uint8_t { kIsLeftOut, kEndsTheBuild };

  // None only where a part past the budget ends the build.
  [[nodiscard]] static auto BuildOf(
      const NumberedCondition& condition, std::size_t node_budget,
      PartPastBudget part, RandomizeWork& work) -> std::optional<ConstraintBdd>;

  // A decision on drawn bit `level`; nodes 0 and 1 are false and true, at the
  // level past the last.
  struct Node {
    std::uint32_t level;
    std::uint32_t low;
    std::uint32_t high;
  };

  bool exact_ = true;
  std::uint32_t levels_ = 0;
  std::uint32_t root_ = 0;
  std::vector<Node> nodes_;
  // How many values of the bits from a node's level on reach true from it.
  std::vector<Natural> counts_;
};

}  // namespace lyra::runtime
