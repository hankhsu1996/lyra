#pragma once

#include <cstdint>
#include <span>
#include <vector>

#include "lyra/runtime/constraint_circuit.hpp"

namespace lyra::runtime {

// `conjuncts` in the order a decision diagram joins them: each next the one
// reading fewest inputs that none before it reads, so an input enters the
// diagram as late as it can and the conjuncts reading it follow close behind (a
// conjunction schedule; Moon, Hachtel and Somenzi, FMCAD 2000).
[[nodiscard]] auto ScheduleOf(
    const ConstraintCircuit& circuit, std::span<const CircuitLiteral> conjuncts)
    -> std::vector<CircuitLiteral>;

// The inputs `condition` reads, by their positions among the circuit's, in an
// order a decision diagram of it stays small in.
//
// What a diagram tells apart at one input is what the part of the circuit
// before the input hands to the part after, so it stays narrow where few nodes
// are read across any one place in the order. Which order that is depends on
// how the conjuncts tie their inputs, and no one rule finds it, so two are laid
// out, how many nodes each has read across is counted, and the one that has
// fewest at its widest is taken.
//
// Each starts from walks of the conjuncts in turn, the deeper of a gate's two
// inputs first (Malik, Wang, Brayton and Sangiovanni-Vincentelli, ICCAD 1988),
// each conjunct's new inputs set among those of its own already placed rather
// than after all of them (Fujii, Ootomo and Hori, ICCAD 1993). Next is the
// conjunct reading fewest inputs no conjunct before it reads, in the one, and
// the one with the largest share of its inputs already placed, in the other.
// The order is turned round where that is read across less, and the nodes that
// read each other are then pulled together (FORCE; Aloul, Markov and Sakallah,
// GLSVLSI 2003).
[[nodiscard]] auto DecisionOrderOf(
    const ConstraintCircuit& circuit, CircuitLiteral condition)
    -> std::vector<std::uint32_t>;

}  // namespace lyra::runtime
