// N clocked procedures, each a `begin`-`end` around one statement on a
// variable of its own. A procedure is no branch of the hierarchy (LRM 23.6) and
// an unnamed block without declarations no scope at all (LRM 9.3.4), so a step
// adds the procedure's own body and its variable, and no class. Its constants
// include the record of how its body is called. Its record of its kind and
// what it accesses is one for every procedure that reads alike, as each of
// these does, and where it is written is a static datum of its own.
// @each-adds: bytes,
// @each-adds: mir.fields 1, lir.members 1,
// @each-adds: mir.callables 2, lir.functions 4,
// @each-adds: mir.closures 2, lir.closures 2, mir.captures 4, lir.captures 4,
// @each-adds: mir.constants 2, lir.constants 2, mir.static data 1,
// @each-adds: mir.types 6, lir.types 6
// @each-adds: mir.statements 22
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked, llvm.entries walked, cpp.entries walked
module Top #(parameter int N = 4);
  logic clk;
  logic [7:0] [[q{i}|, ]];

[[  always @(posedge clk) begin q{i} <= q{i} + 1; end|
]]
endmodule
