// A generate block reading a bit of a value of N packed dimensions through a
// select at each, every index the block's genvar: a constant select (LRM
// 11.5.3) whose position each object computes as it is built (LRM 7.4.5,
// 11.5.1). N is how many selects reach the bit, and each one more is one more
// step of that computation, never a copy of the steps before it, and one more
// level of the read the block writes, which nests as deep as its selects do.
// @each-adds: bytes, mir.statements, mir.constants, lir.constants
// @each-adds: mir.nesting depth 1, deepest nesting 1 along cpp
// @each-adds: hir.entries walked, mir.entries walked, lir.entries walked,
// @each-adds: llvm.entries walked, cpp.entries walked
module Top #(parameter int N = 4);
  logic [[ [0:0]|]] q;
  logic y [1];
  for (genvar i = 0; i < 1; i += 1) begin : g
    assign y[i] = q[[ [i]|]];
  end
endmodule
