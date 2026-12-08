// A function of N inputs, called with N arguments.
// @each-adds: bytes,
// @each-adds: mir.constants 1, lir.constants 1
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked, llvm.entries walked, cpp.entries walked
module Top #(parameter int N = 4);
  function automatic int f([[input int x{i}|, ]]);
    return x0 + x{last};
  endfunction

  int r;

  initial r = f([[{i}|, ]]);
endmodule
