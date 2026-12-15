// A child of N output ports, each connected to its own variable. Each port's
// assignment has a record of its kind and where it is written, and it and the
// port's drive a record of how its body is called and a function stating what
// it writes; the drives are written at the one instance and share theirs.
// @each-adds: bytes,
// @each-adds: mir.callables 6, lir.functions 6, mir.fields 3, lir.members 3,
// @each-adds: mir.constants 8, lir.constants 8, mir.static data 1
// @each-adds: mir.statements 29
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked, llvm.entries walked, cpp.entries walked
module Child #(parameter int N = 4) ([[output int p{i}|, ]]);
  [[assign p{i} = {i};| ]]
endmodule

module Top #(parameter int N = 4);
  int [[w{i}|, ]];

  Child #(.N(N)) c([[.p{i}(w{i})|, ]]);
endmodule
