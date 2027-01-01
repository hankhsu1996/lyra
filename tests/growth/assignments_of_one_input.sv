// N continuous assignments written in one scope (LRM 10.3), each reading what
// the one before it writes and the one input all of them rest on, so all of
// them run as one, and one procedure that changes that input at time 1. A step
// adds an assignment's body, its part of the body that runs them all, and its
// record, which says how it runs by itself and which of the inputs of all of
// them it reads. The run holds one process and one wait however many there are,
// and what grows is the room it reads one process's accesses into, which is as
// large as the most any process has: 128 bytes for each part written, twice
// over where the room has just doubled.
// @each-adds: bytes,
// @each-adds: mir.callables 1, lir.functions 1,
// @each-adds: mir.constants 7, lir.constants 7, mir.static data 1,
// @each-adds: mir.statements 7
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked, llvm.entries walked, cpp.entries walked
// @each-adds: held.bytes after ranking at most 300 along llvm,
// @each-adds: held.most bytes while ranking at most 380 along llvm,
// @each-adds: held.most bytes while not ranking at most 360 along llvm
module Top #(parameter int N = 4);
  logic a = 0;
  logic [N:0] s;
  assign s[0] = a;
[[  assign s[{i} + 1] = s[{i}] ^ a;|
]]
  initial #1 a = 1;
endmodule
