// A scan of N values, each into its own variable, which the procedure states
// it writes.
// @each-adds: bytes,
// @each-adds: mir.fields 1, lir.members 1,
// @each-adds: mir.constants 3, lir.constants 3
// @each-adds: mir.statements 3
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked, llvm.entries walked, cpp.entries walked
module Top #(parameter int N = 4);
  int [[v{i}|, ]];
  int n;

  initial n = $sscanf("[[{i}| ]]", "[[%d|]]", [[v{i}|, ]]);
endmodule
