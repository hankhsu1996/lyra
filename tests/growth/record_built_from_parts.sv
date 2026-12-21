// A structure of N members, each a 128-bit vector, given a value by a pattern
// whose members each read one variable, as a local's initializer. Each member
// is made where it lies in the structure, so the procedure holds nothing more
// for it than the structure. The structure's typedef states each member in its
// typespec, one constant more for each.
// @each-adds: bytes, mir.constants 2, lir.constants 2, mir.statements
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
