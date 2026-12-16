// N instances of one module, a checker bound into each by a directive of its
// own (LRM 23.11), every directive writing the same text. Each directive's
// text is a part of the object it was bound into as if written there, so each
// instance is a lowering of its own, and each comes out as the one body: where
// a directive's text lies is a fact of the object, stated where the design
// makes it, so a step adds the object and where its directive lies, and no
// body and no code.
// @each-adds: bytes,
// @each-adds: hir.lowerings 1, hir.members read, hir.entries walked,
// @each-adds: mir.entries walked, lir.entries walked, llvm.entries walked,
// @each-adds: cpp.entries walked
module Checker (input int x);
  initial #1 if (x != 2) $error("bad");
endmodule

module Target;
  int v = 1;
endmodule

module Top #(parameter int N = 4);
[[  Target t{i} ();|
]]
endmodule

[[bind Top.t{i} Checker c (.x(v + 1));|
]]
