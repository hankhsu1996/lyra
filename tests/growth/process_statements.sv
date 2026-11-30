// N statements in a process that never stops, which is an ordinary function.
// @each-adds: bytes,
// @each-adds: mir.constants 1, lir.constants 1
// @each-adds: mir.statements 2
module Top #(parameter int N = 4);
  bit z;
  int c;

  initial begin
    [[if (z) c = {i};| ]]
  end
endmodule
