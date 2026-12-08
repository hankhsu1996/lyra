// One module instantiated as an array of instances (LRM 23.3.2). N is how many
// elements the array has.
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: llvm.entries walked, cpp.entries walked
module Leaf (input var bit c);
  int count;
  always @(posedge c) count <= count + 1;
endmodule

module Top #(parameter int N = 4);
  bit clk;
  Leaf u [N] (.c(clk));
endmodule
