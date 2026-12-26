// N clocked procedures, each a `begin`-`end` around one statement on a
// variable of its own. A procedure is no branch of the hierarchy (LRM 23.6) and
// an unnamed block without declarations no scope at all (LRM 9.3.4), so a step
// adds the procedure's own body and its variable, and no class. Its constants
// include the record of how its body is called and its record of its kind,
// what it accesses and where it is written, which is its own because no other
// procedure is written where it is; where it is written is a static datum of
// its own. What it accesses is four more: where its variable lies, the part it
// reads, the part it writes, and the record of the two. Its event control waits
// on an edge alone, which a write finds without a comparison of its own.
// @each-adds: bytes,
// @each-adds: mir.fields 1, lir.members 1,
// @each-adds: mir.callables 2, lir.functions 3,
// @each-adds: mir.closures 1, lir.closures 1, mir.captures 2, lir.captures 2,
// @each-adds: mir.constants 7, lir.constants 7, mir.static data 1,
// @each-adds: mir.types 3, lir.types 3
// @each-adds: mir.statements 15
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked, llvm.entries walked, cpp.entries walked
module Top #(parameter int N = 4);
  logic clk;
  logic [7:0] [[q{i}|, ]];

[[  always @(posedge clk) begin q{i} <= q{i} + 1; end|
]]
endmodule
