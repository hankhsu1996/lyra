// N automatic variables alive across N stops: every stop's way out ends the same
// variables, so a step adds one variable and one stop. Each stop waits on an
// edge alone, which a write finds without a comparison of its own.
// @each-adds: bytes,
// @each-adds: mir.statements 11
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked, llvm.entries walked, cpp.entries walked
module Top #(parameter int N = 4);
  bit clk;
  int c;

  initial begin
    [[automatic string s{i} = "x";| ]]
    [[@(posedge clk);| ]]
    [[c = c + s{i}.len();| ]]
  end
endmodule
