// N variables, one in each block of a generate loop, each read whole by a
// select of every bit, `a[31:0]`, in an always_comb of its block and changed
// once at time 1. A select of every bit names all of the variable, so the
// variable keeps what one read by its name does, a list of who waits on it, and
// nothing about which bits they read. The bound holds what a block does, its two
// procedures among it, and leaves no room for that.
// @each-adds: hir.members read, hir.entries walked,
// @each-adds: held.bytes after ranking at most 1300 along llvm,
// @each-adds: held.most bytes while ranking at most 1400 along llvm,
// @each-adds: held.most bytes while not ranking at most 1300 along llvm
module Top #(parameter int N = 4);
  for (genvar i = 0; i < N; i++) begin : each
    logic [31:0] a = '0, y;
    always_comb y = ~a[31:0];
    initial #1 a = '1;
  end
endmodule
