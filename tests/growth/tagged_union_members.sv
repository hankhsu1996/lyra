// A tagged union of N members, the last of which owns storage, each member
// written and read: every member is reached by its position, and copying the
// union follows the member its tag names.
// @each-adds: bytes,
// @each-adds: mir.constants 3, lir.constants 3
// @each-adds: mir.statements
// @each-adds: hir.entries walked, mir.entries walked, lir.entries walked,
// @each-adds: llvm.entries walked, cpp.entries walked
module Top #(parameter int N = 4);
  typedef union tagged { [[int m{i};| ]] string text; } u_t;

  u_t u, w;
  int sum;

  initial begin
    sum = 0;
    [[u = tagged m{i} {i}; w = u; sum = sum + w.m{i};| ]]
    u = tagged text "last";
    w = u;
  end
endmodule
