// A structure of N members, each a 128-bit vector, given a value by a pattern
// whose members each read one variable, as a local's initializer. Each member
// is made where it lies in the structure, so the procedure holds nothing more
// for it than the structure.
// @each-adds: bytes, mir.constants 1, lir.constants 1, mir.statements
// @each-adds: hir.entries walked, mir.entries walked, lir.entries walked,
// @each-adds: llvm.entries walked, cpp.entries walked
module Top #(parameter int N = 4);
  typedef struct { [[logic [127:0] m{i};| ]] } s_t;

  logic [127:0] v = '1;

  initial begin
    automatic s_t a = '{[[v|, ]]};
    v = a.m0;
  end
endmodule
