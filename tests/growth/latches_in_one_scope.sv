// N `always_latch` procedures written in one scope, each enabled by a bit of
// its own and copying a bit of its own (LRM 9.2.2.3), so each waits on two
// parts, and one procedure that opens every latch at time 1, after which the
// latches are ranked and each makes a nonblocking update (LRM 10.4.2). Each
// latch is a procedure of its own text, so a step adds its body and its record.
// What the run holds for each latch is held to a bound: 72 bytes for a process
// and 48 for each part it waits on, 13 for each part a change was told to once
// time has advanced, and while the updates are pending 48 for each.
// @each-adds: bytes,
// @each-adds: mir.callables 2, lir.functions 3,
// @each-adds: mir.closures 1, lir.closures 1, mir.captures 2, lir.captures 2,
// @each-adds: mir.constants 7, lir.constants 7, mir.static data 1,
// @each-adds: mir.types 3, lir.types 3
// @each-adds: mir.statements 18
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked, llvm.entries walked, cpp.entries walked
// @each-adds: held.bytes after ranking at most 168 along llvm,
// @each-adds: held.most bytes while ranking at most 168 along llvm,
// @each-adds: held.most bytes while not ranking at most 229 along llvm
module Top #(parameter int N = 4);
  logic [N-1:0] en, d, q;
[[  always_latch if (en[{i}]) q[{i}] <= d[{i}];|
]]
  initial #1 en = '1;
endmodule
