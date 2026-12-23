#pragma once

#include <cstdint>
#include <span>
#include <vector>

#include "lyra/runtime/constraint_circuit.hpp"

namespace lyra::runtime {

// A draw of some inputs of a condition, restated so that an input the others
// give is not drawn.
//
// Where a condition states that an input equals something -- another input, a
// constant, a product, the outcome of a comparison -- or that it adds up with
// others to something, the input has no choice of its own once those are
// chosen. Working it out from them takes it out of the condition, and each
// answer of what is left is exactly one answer of the whole, so a value drawn
// uniformly among the first gives one drawn uniformly among the second. The
// inputs left are an independent support of the condition (Chakraborty, Meel
// and Vardi, DAC 2014), found from the relations its gates state as Soos and
// Meel find one (ICCAD 2022), and replacing the rest before a diagram is built
// is how Yuan, Albin, Aziz and Pixley simplify constraints a decision diagram
// solves (ICCAD 2002). An input that only several relations taken together
// give is drawn like any other.
//
// A drawn input is taken out only where everything it is worked out from is
// drawn: what a draw weighs is the values of the drawn inputs, however many
// ways the others complete them, so one worked out from an input the draw does
// not decide has a choice of its own.
struct IndependentDraw {
  // Holds what the asked inputs and the condition left read, and nothing else.
  // What the asked inputs read comes first.
  ConstraintCircuit circuit;
  CircuitLiteral condition;
  // Its inputs in the order a decision diagram of the condition decides them.
  std::vector<std::uint32_t> order;
  // The inputs of `circuit` left to draw.
  std::vector<std::uint32_t> inputs;
  // Each input the draw asked for, in the order asked, as what `inputs` make
  // it.
  std::vector<CircuitLiteral> asked;
};

// The draw of `inputs`, distinct inputs of `circuit`, among the values that
// some value of every other input completes into one making `condition` true.
// `order` lists every input of `circuit` the condition reads as a decision
// diagram of it decides them, and the inputs left keep that order.
[[nodiscard]] auto IndependentDrawOf(
    const ConstraintCircuit& circuit, CircuitLiteral condition,
    std::span<const std::uint32_t> inputs, std::span<const std::uint32_t> order)
    -> IndependentDraw;

}  // namespace lyra::runtime
