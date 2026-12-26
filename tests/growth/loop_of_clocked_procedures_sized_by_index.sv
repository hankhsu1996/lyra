// A generate loop whose blocks each hold a clocked procedure that reduces a
// part one bit wider than the block before reduced (LRM 9.2.2.4, 27.4), so
// each is a procedure of its own over a type of its own, and none of them waits
// anywhere but for its clock. Which bit a block writes is computed as the block
// is constructed, since blocks of one text may differ in it, so each holds two
// numbers its procedure's record of what it writes reads: where the bit lies,
// and whether the index names one at all (LRM 11.5.1). N is how many blocks the
// loop counts out.
// @each-adds: mir.fields 2, lir.members 2,
// @each-adds: mir.callables 1, mir.types 1, lir.functions 1, lir.types 1, bytes,
// @each-adds: mir.static data 1,
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked, llvm.entries walked, cpp.entries walked
module Top #(parameter int N = 4);
  logic clk;
  logic [N-1:0] d;
  logic [N-1:0] q;
  for (genvar i = 0; i < N; i += 1) begin : g
    always_ff @(posedge clk) q[i] <= ^d[i:0];
  end
endmodule
