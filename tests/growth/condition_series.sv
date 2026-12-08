// A condition of N clauses joined by `&&&`, each a bit that cannot be unknown:
// a list the source writes, which a step makes one longer and no deeper (LRM
// 12.6.2).
// @each-adds: bytes,
// @each-adds: mir.fields 1, lir.members 1,
// @each-adds: mir.constants 1, lir.constants 1
// @each-adds: mir.statements 3
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked, llvm.entries walked, cpp.entries walked
module Top #(parameter int N = 4);
  bit [[b{i}|, ]];
  bit held;

  initial begin
    if ([[b{i}| &&& ]]) held = 1;
  end
endmodule
