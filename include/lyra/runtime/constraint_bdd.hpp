#pragma once

#include <cstddef>
#include <cstdint>
#include <span>
#include <utility>
#include <vector>

#include "lyra/runtime/constraint_circuit.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/rng.hpp"

namespace lyra::runtime {

// A condition of a constraint circuit as a draw of some of its inputs sees
// it, numbered by itself alone: its inputs in the order a diagram decides
// them, then each gate in the order the walks from its conjuncts finish it.
// Two conditions that state the same thing about the drawn bits the same way
// are equal, whatever else the circuits around them hold, and what this
// states is all a diagram is built from.
//
// The condition is the conjunction of its conjuncts, the parts its top-level
// ANDs join. Its inputs are ordered by walks from the conjuncts, the deepest
// conjunct first and the deeper of a gate's two inputs walked first (Malik,
// Wang, Brayton and Sangiovanni-Vincentelli, ICCAD 1988; CUDD's nanotrav
// orders a network's inputs so), each conjunct's new inputs set among those of
// its own an earlier conjunct placed rather than after all of them (Fujii,
// Ootomo and Hori, ICCAD 1993). Bits one relation ties then stand next to each
// other: a comparison, or a value equal to a sum, decides its operands' bits a
// position at a time, and its diagram grows with their width rather than with
// how many values one of them holds. The conjuncts are
// listed in the order they are joined, each next the one reading fewest
// inputs that none before it reads (a conjunction schedule; Moon, Hachtel and
// Somenzi, FMCAD 2000).
struct CanonicalCondition {
  // Whether the draw decides each input, in the inputs' order; one it does
  // not is summed out of the diagram.
  std::vector<bool> drawn;
  // How many of the inputs the condition reads; those after them are drawn
  // bits it does not read.
  std::uint32_t read = 0;
  // The two inputs of each gate in turn, each a literal over the numbering: 0
  // for false, then the inputs and the gates, doubled and plus one where
  // negated.
  std::vector<std::uint32_t> words;
  // The conjuncts in the order scheduled, each a literal over the numbering.
  std::vector<std::uint32_t> conjuncts;

  // The two literals the gate numbered `node` reads.
  [[nodiscard]] auto FaninOf(std::uint32_t node) const
      -> std::pair<std::uint32_t, std::uint32_t> {
    const std::size_t gate = node - 1 - drawn.size();
    return {words[2 * gate], words[(2 * gate) + 1]};
  }

  auto operator==(const CanonicalCondition&) const -> bool = default;

  struct Hash {
    auto operator()(const CanonicalCondition& condition) const -> std::size_t;
  };
};

// A draw's condition in canonical form, and where each bit the draw asked for
// lies among the bits a diagram of it decides, in the order the draw asked.
struct CanonicalDraw {
  CanonicalCondition condition;
  std::vector<std::uint32_t> level_of_drawn;
};

// `condition` as a draw of `drawn` sees it.
[[nodiscard]] auto CanonicalConditionOf(
    const ConstraintCircuit& circuit, CircuitLiteral condition,
    std::span<const std::uint32_t> drawn) -> CanonicalDraw;

// `condition` built in `circuit`, which holds nothing yet: its inputs become
// the circuit's, in their order.
[[nodiscard]] auto Instantiate(
    const CanonicalCondition& condition, ConstraintCircuit& circuit)
    -> CircuitLiteral;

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
// that do, or of every value where summing the other inputs out does not fit
// either, so it holds every value the condition makes true and others
// besides. A value drawn from it and kept only where the whole condition
// holds is drawn uniformly among those the condition makes true (von
// Neumann, 1951).
class ConstraintBdd {
 public:
  // The diagram of `condition`, built by a decision-diagram package (CUDD;
  // Somenzi) that stops an operation once about `node_budget` nodes are live
  // while it is built. The conjuncts are joined one at a time, in the order
  // scheduled, and one whose own diagram or whose joining passes the budget,
  // or whose joining grows the diagram by more than its own diagram and its
  // share of the budget left, is left out, so what is left out is a property
  // of the condition and the budget alone.
  [[nodiscard]] static auto Build(
      const CanonicalCondition& condition, std::size_t node_budget)
      -> ConstraintBdd;

  // Whether the diagram holds exactly the values the condition makes true,
  // rather than more.
  [[nodiscard]] auto Exact() const -> bool {
    return exact_;
  }
  [[nodiscard]] auto Empty() const -> bool;
  // The memory the diagram holds.
  [[nodiscard]] auto HeldBytes() const -> std::size_t;

  // One value of every drawn bit, in the inputs' order, uniformly among those
  // the diagram holds. The diagram is not empty.
  [[nodiscard]] auto Draw(DrawRng& rng) const -> std::vector<bool>;

 private:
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
