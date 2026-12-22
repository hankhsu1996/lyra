// N instances of one module, a module bound into each by a directive of its
// own (LRM 23.11), every directive writing the same text. Each directive's
// text is a part of the object it was bound into as if written there, so each
// instance is a lowering of its own, and each comes out as the one body of its
// module: where a directive's text lies is a fact of the object, stated where
// the design makes it. The module it binds in is an instance of that module
// under the same values in every target, so it is lowered once. So a step adds
// the instance the holding module writes, and where the directive's text lies
// in that object, the instance and its connection each at its own place, and no
// body.
// @each-adds: bytes,
// @each-adds: hir.lowerings 1, hir.declarations 2, hir.members read,
// @each-adds: hir.entries walked,
// @each-adds: mir.entries walked, lir.entries walked, llvm.entries walked,
// @each-adds: cpp.entries walked
// @each-adds: mir.fields 1, lir.members 1, mir.statements 4,
// @each-adds: mir.constants 4, lir.constants 4, mir.static data 5
// @each-adds: design root.construction records 1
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
