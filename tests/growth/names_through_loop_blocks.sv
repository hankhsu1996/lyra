// N uses of one variable of a loop's block (LRM 27.4) by its hierarchical name
// (LRM 23.6), the block picked by a constant and, from within the loop, by an
// expression of its index. However often a name is written it reaches the same
// variable, which an object finds once, so a use adds the statement holding it
// and nothing to what the object keeps.
// @each-adds: bytes,
// @each-adds: mir.statements 4,
// @each-adds: hir.entries walked, mir.entries walked,
// @each-adds: llvm.entries walked, cpp.entries walked
module Leaf;
  int data;
endmodule

module Top #(parameter int N = 4);
  int value;

  for (genvar k = 0; k < 4; k++) begin : g
    Leaf leaf ();

    initial begin
[[      g[(k + 1) % 4].leaf.data = value;|
]]
    end
  end

  initial begin
[[    g[2].leaf.data = value;|
]]
  end
endmodule
