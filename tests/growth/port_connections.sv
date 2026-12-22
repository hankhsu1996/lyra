// A child of N output ports, each connected to its own variable. Each port's
// assignment has a record of its kind, a static datum of where it is written, a
// record of how its body is called and a record of what it accesses. Each
// connection gives the whole of its port, unchanged, to a variable of the
// port's type, so nothing is compiled for it: the variable holds a value of its
// own beside the member it is read through, the parent reaches the port by a
// route it keeps, and where the connection is written is a static datum too.
// @each-adds: bytes,
// @each-adds: mir.callables 2, lir.functions 2, mir.fields 4, lir.members 4,
// @each-adds: mir.constants 9, lir.constants 9, mir.static data 2
// @each-adds: mir.statements 15
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked, llvm.entries walked, cpp.entries walked
module Child #(parameter int N = 4) ([[output int p{i}|, ]]);
  [[assign p{i} = {i};| ]]
endmodule

module Top #(parameter int N = 4);
  int [[w{i}|, ]];

  Child #(.N(N)) c([[.p{i}(w{i})|, ]]);
endmodule
