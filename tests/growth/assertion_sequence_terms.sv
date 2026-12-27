// A concurrent assertion whose sequence states N Booleans, one a tick (LRM
// 16.7). An attempt waits for one of them at a time, so a step adds the word
// saying which attempts wait for its Boolean, the test of it and the clearing
// of the word as an attempt ends, and nothing that follows how many stand
// beside it.
// @each-adds: bytes,
// @each-adds: mir.fields 1, lir.members 1,
// @each-adds: mir.constants 1, lir.constants 1, mir.static data 1,
// @each-adds: mir.statements 12
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked, llvm.entries walked, cpp.entries walked
module Top #(parameter int N = 4);
  logic clk;
  logic a;
  logic [[b{i}|, ]];

  a_chained: assert property (@(posedge clk) a |-> ##1 [[b{i}| ##1 ]]);

  initial #20 $finish;
endmodule
