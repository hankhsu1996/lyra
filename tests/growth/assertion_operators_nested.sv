// Concurrent assertions of an operator with another inside it, N deep: `and`
// and `intersect` of sequences (LRM 16.9.5, 16.9.6), `throughout` (LRM 16.9.9),
// `|->` (LRM 16.12.7) and `accept_on` (LRM 16.12.14). An operator can end what
// is in progress in it and asks who still is, whatever that is made of, so a
// step adds its operators and nothing that follows how many stand around or
// inside them. What stands inside begins at the tick the operator around it
// does. The condition of an abort is tested between ticks too, so each has a
// closure that reads it for the process waiting on it.
// @each-adds: bytes,
// @each-adds: mir.closures 1, lir.closures 1, mir.captures 2, lir.captures 2,
// @each-adds: lir.functions 1, mir.types 3, lir.types 3,
// @each-adds: mir.fields 2, lir.members 2,
// @each-adds: mir.constants 2, lir.constants 2, mir.static data 7,
// @each-adds: mir.statements 144,
// @each-adds: mir.nesting depth 2, deepest nesting along cpp,
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked, llvm.entries walked, cpp.entries walked,
// @each-adds: llvm.backward branches 2 along llvm
module Top #(parameter int N = 4);
  logic clk;
  logic s;
  logic [[b{i}|, ]];
  logic [[c{i}|, ]];

  a_and: assert property (@(posedge clk)
    s |-> [[(| ]] (s ##1 s) [[ and (b{i} ##[1:3] c{i}))| ]]);
  a_intersect: assert property (@(posedge clk)
    s |-> [[(| ]] (s ##[1:9] s) [[ intersect (b{i} ##[1:3] c{i}))| ]]);
  a_throughout: assert property (@(posedge clk)
    s |-> [[b{i} throughout (| ]] s ##[1:3] s [[)| ]]);
  a_implies: assert property (@(posedge clk) [[b{i} |-> (| ]] s |=> s [[)| ]]);
  a_abort: assert property (@(posedge clk)
    [[accept_on (b{i}) (| ]] s ##[1:3] s [[)| ]]);

  initial #20 $finish;
endmodule
