// N continuous assignments written in one scope (LRM 10.3), each reading an
// element of its own and the one value all of them read, so no two rest on the
// same inputs and each runs by itself, and one procedure that changes one
// element at time 1. A step adds an assignment's body and its record, and to
// the run a process and the two places its wait, built from that record,
// watches.
// @each-adds: bytes,
// @each-adds: mir.callables 1, lir.functions 1,
// @each-adds: mir.constants 8, lir.constants 8, mir.static data 1,
// @each-adds: mir.statements 6
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked, llvm.entries walked, cpp.entries walked
// @each-adds: held.bytes after ranking at most 265 along llvm,
// @each-adds: held.most bytes while ranking at most 315 along llvm,
// @each-adds: held.most bytes while not ranking at most 265 along llvm
module Top #(parameter int N = 4);
  logic [7:0] v[N], x[N];
  logic [7:0] k = 5;
[[  assign x[{i}] = v[{i}] ^ k;|
]]
  initial #1 v[0] = 1;
endmodule
