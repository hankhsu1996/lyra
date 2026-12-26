// A concurrent assertion whose sequence changes clock N times, each part a
// Boolean of its own under a clock of its own (LRM 16.13.1). What waits for a
// clock is a process of the scope, so a step adds that process, its record and
// where the record says the clock is written, the clock, whether it has ticked
// in the time step, and the condition the part reads, and nothing that follows
// how many clocks stand beside it.
// @each-adds: bytes,
// @each-adds: mir.fields 3, lir.members 3,
// @each-adds: mir.callables 2, lir.functions 2,
// @each-adds: mir.constants 4, lir.constants 4, mir.static data 2,
// @each-adds: mir.statements 56
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked, llvm.entries walked, cpp.entries walked
module Top #(parameter int N = 4);
  logic [[c{i}|, ]];
  logic [[b{i}|, ]];

  a_chained: assert property ([[@(posedge c{i}) b{i}| ##1 ]]);

  initial #20 $finish;
endmodule
