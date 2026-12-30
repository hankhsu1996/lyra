// Combinational logic of N steps, each an operator that settles its answer from
// one side at some values: a chain of `&` and `|` (LRM 11.4.8), a conditional
// operator nested as deep as there are steps (LRM 11.4.11), and an `if` with no
// `else` (LRM 12.4). What such a body's result rests on is asked by a second
// function beside it, which has every operand and every statement of the body
// once, so a step adds to both what its own text is worth.
// @each-adds: bytes, mir.statements, mir.constants, lir.constants
// @each-adds: mir.nesting depth, deepest nesting along cpp
// @each-adds: hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked, llvm.entries walked, cpp.entries walked
module Top #(parameter int N = 4);
  logic [7:0] a, b, c, chained, chosen, held;

  assign chained = a [[ & b | (c ^ 8'({i}))|]];
  assign chosen = [[a == 8'({i}) ? b ^ 8'({i}) : |]] c;

  always_latch begin
[[    if (a == 8'({i})) held = b & c;|
]]
  end
endmodule
