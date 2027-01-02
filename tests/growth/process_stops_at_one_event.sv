// N event controls in the one loop of a process, all at the same event: they
// are stops at one wait, so a stop adds itself and what follows it, and no wait
// for the process to hold or to end on the way out.
// @each-adds: bytes,
// @each-adds: mir.constants 1, lir.constants 1
// @each-adds: mir.statements 3
// @each-adds: hir.entries walked, mir.entries walked, lir.entries walked,
// @each-adds: llvm.entries walked, cpp.entries walked
module Top #(parameter int N = 4);
  bit clk;
  int c;

  always begin
    [[@(posedge clk) c = {i};| ]]
  end
endmodule
