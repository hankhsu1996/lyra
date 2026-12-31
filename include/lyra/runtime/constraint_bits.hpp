#pragma once

#include <cstdint>
#include <span>
#include <vector>

#include "lyra/runtime/constraint_circuit.hpp"
#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/randomize_work.hpp"
#include "lyra/runtime/value_set.hpp"

namespace lyra::runtime {

// How a value nothing holds is written: its low bits are chosen, and the rest
// are the last of those again, or clear.
struct LeafBits {
  std::uint32_t chosen = 0;
  bool sign_extended = false;

  // The value of `width` bits whose chosen bits are those of `low`.
  [[nodiscard]] auto Extended(std::uint64_t low, std::uint32_t width) const
      -> std::uint64_t;
};

// The fewest bits that write every number of `numbers`, which are of `width`
// bits and are not none.
[[nodiscard]] auto FewestBits(const ValueSet& numbers, std::uint32_t width)
    -> LeafBits;

// The bits of each term of `list`, in its order, stated in `circuit`. The bits
// chosen of each value nothing holds become inputs of the circuit, least
// significant first, as the list first meets it. What the circuit costs is
// spent of `work` as it is made, so that one too large is never made whole.
[[nodiscard]] auto BitsOf(
    const TermList& list, ConstraintCircuit& circuit, RandomizeWork& work)
    -> std::vector<CircuitBits>;

// The same where each of the values, by its number, is written as `leaves` say.
[[nodiscard]] auto BitsOf(
    const TermList& list, ConstraintCircuit& circuit,
    std::span<const LeafBits> leaves, RandomizeWork& work)
    -> std::vector<CircuitBits>;

}  // namespace lyra::runtime
