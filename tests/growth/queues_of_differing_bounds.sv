// A module declaring N queues of one element type, each with a bound of its
// own, each pushed once. The bound is the variable's and not its type's (LRM
// 6.22.2, 7.10.5), so every queue is of one type, and the code of each
// operation, and the code through which foreign code reaches a variable by
// name, is that type's, which the first queue already brought. What a queue
// adds in code is its cell beginning as its declaration states and the one push
// the source makes, and in data the bound it states and where the push is.
// @each-adds: bytes,
// @each-adds: mir.fields 1, lir.members 1, mir.statements 2,
// @each-adds: mir.constants 4, lir.constants 4, mir.static data 1
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked, llvm.entries walked, cpp.entries walked
module Top #(parameter int N = 4);
  [[int q{i} [$:{i} + 1];| ]]

  initial begin
    [[q{i}.push_back({i});| ]]
  end
endmodule
