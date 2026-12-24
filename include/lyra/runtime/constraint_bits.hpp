#pragma once

#include <vector>

#include "lyra/runtime/constraint_circuit.hpp"
#include "lyra/runtime/constraint_term.hpp"

namespace lyra::runtime {

// The bits of each term of `list`, in its order, stated in `circuit`. Each
// value nothing holds becomes inputs of the circuit, least significant first,
// as the list first meets it.
[[nodiscard]] auto BitsOf(const TermList& list, ConstraintCircuit& circuit)
    -> std::vector<CircuitBits>;

}  // namespace lyra::runtime
