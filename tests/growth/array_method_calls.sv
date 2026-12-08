// N calls of one array type's reduction method, each a call of the type's one
// body for it rather than a walk of the array written at the call.
// @each-adds: bytes,
// @each-adds: mir.constants 1, lir.constants 1
// @each-adds: mir.statements 1
// @each-adds: hir.entries walked, mir.entries walked, lir.entries walked,
// @each-adds: llvm.entries walked, cpp.entries walked
module Top #(parameter int N = 4);
  int b[3] = '{1, 2, 3};
  int c;

  initial begin
    [[c = b.sum();| ]]
  end
endmodule
