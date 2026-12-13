// A task of N outputs, each written by the task and copied out to its own
// variable when the task returns, which the procedure states it writes.
// @each-adds: bytes,
// @each-adds: mir.fields 1, lir.members 1,
// @each-adds: mir.constants 2, lir.constants 2
// @each-adds: mir.statements 7
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked, llvm.entries walked, cpp.entries walked
module Top #(parameter int N = 4);
  task automatic t([[output int x{i}|, ]]);
    [[x{i} = {i};| ]]
  endtask

  int [[v{i}|, ]];

  initial t([[v{i}|, ]]);
endmodule
