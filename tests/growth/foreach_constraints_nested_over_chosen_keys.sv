// `foreach` constraints nested N deep, each over the element of an associative
// array a random key picks, which may name no entry (LRM 7.9.11, 18.5.7). The
// keys an array holds are counted as the program runs, and what a body states
// is one text for all of them and for a key none of them is, so a level adds
// one loop's own statements, the index the entry is named by among them, the
// place it reports from, and that loop's own nesting.
// @each-adds: bytes, mir.statements 58, mir.static data 1,
// @each-adds: mir.nesting depth 7, deepest nesting along cpp
// @each-adds: hir.entries walked, mir.entries walked, lir.entries walked,
// @each-adds: llvm.entries walked, cpp.entries walked,
// @each-adds: llvm.backward branches 2 along llvm
module Top #(parameter int N = 4);
  class Item;
    rand bit [1:0] k;
    rand bit [7:0] x;
    bit [3:0] rows[bit [1:0]][];
    constraint c {
      [[foreach (rows[k][j{i}])| ]] x != 1;
    }
  endclass

  initial begin
    static Item item = new;
    if (!item.randomize()) $fatal(1, "randomize found no solution");
  end
endmodule
