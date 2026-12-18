// N event controls in the one loop of a process: each wait stands for the whole
// loop, and what they end on the way out is built once however many stops
// reach it. Each waits on an edge alone, which a write finds without a
// comparison of its own, so a stop adds no code beside the process's.
// @each-adds: bytes,
// @each-adds: mir.constants 1, lir.constants 1
// @each-adds: mir.statements 5
// @each-adds: hir.entries walked, mir.entries walked, lir.entries walked,
// @each-adds: llvm.entries walked, cpp.entries walked
module Top #(parameter int N = 4);
  bit clk;
  int c;

  always begin
    [[@(posedge clk) c = {i};| ]]
  end
endmodule
