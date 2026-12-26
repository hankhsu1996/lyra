#pragma once

#include <cstddef>
#include <cstdint>
#include <memory>
#include <optional>
#include <span>
#include <vector>

#include "lyra/runtime/constraint_circuit.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/randomize_work.hpp"
#include "lyra/runtime/rng.hpp"

namespace lyra::runtime {

// The values of some inputs of a condition that the other inputs can complete
// into an assignment making it true, each as likely as any other (LRM 18.5.9).
// Built once, it is never changed, so any number of draws may read it at once,
// and what it is follows from the condition, the inputs and the budget alone,
// so building it again gives the same draws.
//
// An input a relation of the condition gives from others drawn is worked out
// from them rather than drawn. Of what is left, where the decision diagram fits
// the budget, each bit is decided by how many completions each side holds.
// Where it does not, what no conjunct ties together is drawn apart, a uniform
// draw over a product being a uniform draw of each factor. Of a part whose own
// diagram does not fit, every value is listed where there are few, and one is
// chosen by index. Where there are more, a value is drawn from the diagram of
// the constraints that fit and kept only where the whole condition holds, which
// is uniform among the values it holds.
//
// Drawing uniformly among the solutions of an arbitrary condition is #P-hard,
// so no budget serves every condition. There is no sampler of one whose draws
// were not seen to be kept as it was built.
class ConstraintSampler {
 public:
  // The values of `inputs`, distinct inputs of `circuit`, each diagram of some
  // of them making at most about the nodes of `budget`; none where no draw is
  // seen to be kept within a share of its work.
  [[nodiscard]] static auto Of(
      const ConstraintCircuit& circuit, CircuitLiteral condition,
      std::span<const std::uint32_t> inputs, const QuestionBudget& budget,
      RandomizeWork& work) -> std::optional<ConstraintSampler>;
  // The same values, or none where one diagram of them all takes more than
  // `node_budget` nodes to build.
  [[nodiscard]] static auto OfOneDiagram(
      const ConstraintCircuit& circuit, CircuitLiteral condition,
      std::span<const std::uint32_t> inputs, std::size_t node_budget,
      RandomizeWork& work) -> std::optional<ConstraintSampler>;
  ConstraintSampler(const ConstraintSampler&) = delete;
  auto operator=(const ConstraintSampler&) -> ConstraintSampler& = delete;
  ConstraintSampler(ConstraintSampler&&) noexcept;
  auto operator=(ConstraintSampler&&) noexcept -> ConstraintSampler&;
  ~ConstraintSampler();

  // One of the values, each input's bit in the order the inputs were given;
  // none where nothing makes the condition true.
  [[nodiscard]] auto Draw(DrawRng& rng, RandomizeWork& work) const
      -> std::optional<std::vector<bool>>;

  // How many values there are; none where they are too many to list and their
  // diagram does not fit the budget.
  [[nodiscard]] auto Count() const -> std::optional<Natural>;

  // About how many bytes it holds.
  [[nodiscard]] auto HeldBytes() const -> std::size_t;

 private:
  struct Distribution;

  explicit ConstraintSampler(std::unique_ptr<const Distribution> distribution);

  std::unique_ptr<const Distribution> distribution_;
};

}  // namespace lyra::runtime
