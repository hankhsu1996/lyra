// N instances of one module bound into one target by N directives (LRM 23.11),
// every directive giving the same parameter values. Each bound instance is an
// instance of its module under those values, as one a generate loop places
// is, so the module is lowered once whatever N is; each directive's text is a
// part of the target as if written there, so a step adds the instance the
// target holds and what constructing it is handed, where the directive writes
// the instance and where it writes the connection among it.
// @each-adds: bytes, hir.members read, hir.entries walked,
// @each-adds: mir.entries walked, lir.entries walked, llvm.entries walked,
// @each-adds: cpp.entries walked
// @each-adds: mir.fields 3, lir.members 3, mir.callables 2, lir.functions 2,
// @each-adds: mir.statements 15, mir.constants 7, lir.constants 7,
// @each-adds: mir.static data 5, mir.supplied positions 6
module Checker #(parameter int K = 2) (input int x);
  initial #1 if (x != K) $error("bad");
endmodule

module Target;
  int v = 1;
endmodule

module Top #(parameter int N = 4);
  Target t ();
endmodule

[[bind Target Checker c{i} (.x(v + 1));|
]]
