// N concurrent assertions under one clocking event, each reading a value of an
// earlier tick (LRM 16.5, 16.9.3). One process waits for the event and runs
// what every one of them has evaluated, so a step adds the function deciding
// its assertion, the assertion's control and history, and the few statements
// of the process that run them, and no process.
// @each-adds: bytes,
// @each-adds: mir.fields 4, lir.members 4,
// @each-adds: mir.callables 1, lir.functions 3,
// @each-adds: mir.closures 2, lir.closures 2, mir.captures 3, lir.captures 3,
// @each-adds: mir.constants 3, lir.constants 3, mir.static data 3,
// @each-adds: mir.types 6, lir.types 5,
// @each-adds: mir.statements 49
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked, llvm.entries walked, cpp.entries walked,
// @each-adds: llvm.backward branches 1 along llvm
module Top #(parameter int N = 4);
  logic clk;
  logic [[a{i}|, ]];

  [[p{i}: assert property (@(posedge clk) a{i} |-> $past(a{i}));
  |]]

  initial #20 $finish;
endmodule
