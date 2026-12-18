// N event controls one after another in one process: each is built, stopped at
// and ended on its own, so a step adds its own code and nothing to the others'.
// Each waits on an edge alone, which a write finds without a comparison of its
// own, so a stop adds no code beside the process's.
// @each-adds: bytes,
// @each-adds: mir.constants 1, lir.constants 1
// @each-adds: mir.statements 6
// @each-adds: hir.entries walked, mir.entries walked, lir.entries walked,
// @each-adds: llvm.entries walked, cpp.entries walked
module Top #(parameter int N = 4);
  bit clk;
  int c;

  initial begin
    [[@(posedge clk) c = {i};| ]]
  end
endmodule
