#pragma once

#include <cstddef>
#include <cstdint>
#include <memory>
#include <optional>
#include <span>
#include <vector>

#include "lyra/runtime/constraint_circuit.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/rng.hpp"

namespace lyra::runtime {

// The values of some inputs of a condition that the other inputs can complete
// into an assignment making it true, each as likely as any other (LRM 18.5.9).
// Built once, it is never changed, so any number of draws may read it at once,
// and what it is follows from the condition, the inputs and the node budget
// alone, so building it again gives the same draws.
//
// An input a relation of the condition gives from others drawn is worked out
// from them rather than drawn. Of what is left, where the decision diagram fits
// the budget, each bit is decided by how many completions each side holds.
// Where it does not, what no conjunct ties together is drawn apart, a uniform
// draw over a product being a uniform draw of each factor. Of a part whose own
// diagram does not fit, every value is listed where there are few, and one is
// chosen by index. Where there are more, a value is drawn from the diagram of
// the constraints that fit and kept only where the whole condition holds, which
// is uniform among the values it holds. A condition whose draws are never kept
// stops the call as a limit of the tool: drawing uniformly among the solutions
// of an arbitrary condition is #P-hard, so no budget serves every condition,
// and a value drawn from another distribution would answer a different question
// than the one asked.
class ConstraintSampler {
 public:
  // The values of `inputs`, distinct inputs of `circuit`.
  ConstraintSampler(
      const ConstraintCircuit& circuit, CircuitLiteral condition,
      std::span<const std::uint32_t> inputs, std::size_t node_budget);
  ConstraintSampler(const ConstraintSampler&) = delete;
  auto operator=(const ConstraintSampler&) -> ConstraintSampler& = delete;
  ConstraintSampler(ConstraintSampler&&) noexcept;
  auto operator=(ConstraintSampler&&) noexcept -> ConstraintSampler&;
  ~ConstraintSampler();

  // One of the values, each input's bit in the order the inputs were given;
  // none where nothing makes the condition true.
  [[nodiscard]] auto Draw(DrawRng& rng) const
      -> std::optional<std::vector<bool>>;

  // How many values there are; none where they are too many to list and their
  // diagram does not fit the budget.
  [[nodiscard]] auto Count() const -> std::optional<Natural>;

  // About how many bytes it holds.
  [[nodiscard]] auto HeldBytes() const -> std::size_t;

 private:
  struct Distribution;

  std::unique_ptr<const Distribution> distribution_;
};

}  // namespace lyra::runtime
