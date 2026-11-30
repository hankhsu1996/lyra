// A string formatted from N items.
// @each-adds: bytes,
// @each-adds: mir.constants 1, lir.constants 1
// @each-adds: mir.statements
module Top #(parameter int N = 4);
  string s;

  initial s = $sformatf("[[%0d|]]", [[{i}|, ]]);
endmodule
