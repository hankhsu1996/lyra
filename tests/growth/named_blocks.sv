// N clocked procedures, each a named block declaring a static of its own. A
// named block is a scope a path and a `disable` reach (LRM 9.3.4, 9.6.2), and
// what it keeps -- its static and what a `disable` of it ends -- is one cell
// each per instance (LRM 6.21), so a step adds those cells, the procedure's
// own body and the function stating what it writes, and no class. Its
// constants are the block's scope record, where
// the procedure is written, the dump's entry for each variable, which names the
// scope that holds it, the procedure's record of its kind and place, and the
// record of how its body is called.
// @each-adds: bytes,
// @each-adds: mir.fields 3, lir.members 3,
// @each-adds: mir.callables 3, lir.functions 7, lir.type steps 2,
// @each-adds: mir.closures 2, lir.closures 2, mir.captures 4, lir.captures 4,
// @each-adds: mir.constants 5, lir.constants 5, mir.static data 1,
// @each-adds: mir.types 6, lir.types 7
// @each-adds: mir.statements 35
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked, llvm.entries walked, cpp.entries walked
module Top #(parameter int N = 4);
  logic clk;
  logic [7:0] [[q{i}|, ]];

[[  always @(posedge clk) begin : b{i}
    static logic [7:0] s = 0;
    s = s + q{i};
    q{i} <= s;
  end|
]]
endmodule
