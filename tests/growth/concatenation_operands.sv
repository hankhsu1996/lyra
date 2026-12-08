// A concatenation of N one-bit operands, each written at a position of its own.
// @each-adds: bytes,
// @each-adds: mir.fields 1, lir.members 1,
// @each-adds: mir.constants 2, lir.constants 2
// @each-adds: mir.statements 2
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked, llvm.entries walked, cpp.entries walked
module Top #(parameter int N = 4);
  bit [N-1:0] v;
  bit [[b{i}|, ]];

  initial v = {[[b{i}|, ]]};
endmodule
