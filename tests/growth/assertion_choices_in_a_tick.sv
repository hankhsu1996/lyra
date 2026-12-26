// A concurrent assertion whose sequence makes N choices at one tick, each
// between two Booleans (LRM 16.9.7, 16.9.2). The ways through that tick double
// with each choice, and what is written for the property does not: a step adds
// its two Booleans and the tests that choose between them.
// @each-adds: bytes,
// @each-adds: mir.fields 2, lir.members 2,
// @each-adds: mir.constants 2, lir.constants 2, mir.static data 2,
// @each-adds: mir.statements 16
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked, llvm.entries walked, cpp.entries walked
module Top #(parameter int N = 4);
  logic clk;
  logic a, c;
  logic [[x{i}|, ]];
  logic [[y{i}|, ]];

  a_chosen: assert property (
      @(posedge clk) a |=> ([[x{i} or y{i}|) ##0 (]]) ##1 c);

  initial #20 $finish;
endmodule
