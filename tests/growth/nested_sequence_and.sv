// A concurrent assertion whose antecedent nests `and` N deep, each level
// adding one Boolean operand (LRM 16.9.5). An operand of `and` is one sequence,
// stated once however deep it stands, so a level adds what one variable and
// one condition reading it add.
// @each-adds: bytes,
// @each-adds: mir.fields 1, lir.members 1,
// @each-adds: mir.constants 1, lir.constants 1, mir.static data 1,
// @each-adds: mir.statements 7
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked, llvm.entries walked, cpp.entries walked
module Top #(parameter int N = 4);
  logic clk = 0, s = 0;
  logic [[b{i}|, ]];

  always #1 clk = ~clk;

  a_nested: assert property (@(posedge clk) [[(|]]s[[ and b{i})|]] |-> s);

  initial #20 $finish;
endmodule
