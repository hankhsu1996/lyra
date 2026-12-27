// Concurrent assertions with N of something that carries a value (LRM 16.10):
// N assignments of one variable, N parts each with a variable of its own set
// where it begins, N ways to one value (LRM 16.9.7), N sides of an `and` (LRM
// 16.9.5), and N calls at the end of a match (LRM 16.11); and a recursive
// property (LRM 16.12.17) waiting for N sequences. What reads a value names it,
// so a step adds its own part, with the place of its value, and nothing that
// follows how many values stand beside it.
// @each-adds: bytes,
// @each-adds: mir.fields 4, lir.members 4,
// @each-adds: mir.closures 2, lir.closures 2, lir.functions 2,
// @each-adds: mir.captures 5, lir.captures 5,
// @each-adds: mir.types 6, lir.types 5,
// @each-adds: mir.constants 1, lir.constants 1, mir.static data 14,
// @each-adds: mir.statements 348,
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked, llvm.entries walked, cpp.entries walked,
// @each-adds: llvm.backward branches 17 along llvm
module Top #(parameter int N = 4);
  logic clk;
  logic s;
  logic [7:0] a, c;
  logic [[b{i}|, ]];

  function automatic void Hit(logic [7:0] v);
  endfunction

  property Sets;
    logic [7:0] x;
    (s, x = a) ##1 [[(b{i}, x = x + b{i})| ##1 ]] ##1 (c == x);
  endproperty
  a_sets: assert property (@(posedge clk) Sets);

  property Apart;
    logic [7:0] [[x{i}|, ]];
    s ##1 [[(b{i}, x{i} = a) ##[1:3] (c == x{i})| ##[1:2] ]];
  endproperty
  a_apart: assert property (@(posedge clk) Apart);

  property Ways;
    logic [7:0] x;
    ([[(b{i}, x = a + b{i})| or ]]) ##[1:3] (c == x);
  endproperty
  a_ways: assert property (@(posedge clk) Ways);

  property Sides;
    logic [7:0] [[x{i}|, ]];
    [[((b{i}, x{i} = a) ##[1:3] (c == x{i}))| and ]];
  endproperty
  a_sides: assert property (@(posedge clk) Sides);

  property Calls;
    logic [7:0] x;
    (s, x = a) ##1 [[(b{i}, Hit(x))| ##[1:2] ]];
  endproperty
  a_calls: assert property (@(posedge clk) Calls);

  property Recurs;
    s |-> [[(b{i} ##[1:3] s)| or ]] or (nexttime Recurs);
  endproperty
  a_recurs: assert property (@(posedge clk) Recurs);

  initial #20 $finish;
endmodule
