#pragma once

#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <vector>

#include "lyra/runtime/constraint_circuit.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/rng.hpp"

namespace lyra::runtime {

// Draws from conditions of one constraint circuit: a value of some inputs,
// uniformly among those the other inputs can complete into an assignment making
// the condition true (LRM 18.5.9).
//
// What a draw returns follows from the condition and the generator alone,
// never from what was drawn or built before (LRM 18.14), so how a condition
// is drawn from is decided by the condition and the node budget alone. An
// input a relation of the condition gives from others drawn is worked out from
// them rather than drawn. Of what is left, where the decision diagram fits the
// budget, each bit is decided by how many completions each side holds. Where it
// does not, every value is listed where there are few, and one is chosen by
// index. Where there are more, a value is drawn from the diagram of the
// constraints that fit and kept only where the whole condition holds, which is
// uniform among the values it holds. A condition whose draws are never kept
// stops the call as a limit of the tool: drawing uniformly among the solutions
// of an arbitrary condition is #P-hard, so no budget serves every condition,
// and a value drawn from another distribution would answer a different question
// than the one asked.
class ConstraintSampler {
 public:
  ConstraintSampler(const ConstraintCircuit& circuit, std::size_t node_budget);

  // A value of `inputs`, in their order, such that some value of every other
  // input makes `condition` true; none where nothing makes it true.
  [[nodiscard]] auto Draw(
      CircuitLiteral condition, std::span<const std::uint32_t> inputs,
      DrawRng& rng) const -> std::optional<std::vector<bool>>;

  // How many values of `inputs` some value of every other input completes into
  // an assignment making `condition` true; none where they are too many to list
  // and their diagram does not fit the budget.
  [[nodiscard]] auto Count(
      CircuitLiteral condition, std::span<const std::uint32_t> inputs) const
      -> std::optional<Natural>;

 private:
  const ConstraintCircuit* circuit_;
  std::size_t node_budget_;
};

}  // namespace lyra::runtime
