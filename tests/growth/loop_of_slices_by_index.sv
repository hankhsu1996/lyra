// A generate loop whose blocks each select a part of one value by the index
// their construction is handed (LRM 27.4), then sum the indices of that part's
// elements and ask where its range starts (LRM 7.4.6, 7.12.4, 20.7). The front
// end types each block's part with the indices it selects, so the blocks differ
// in those numbers and in nothing they state: they are one body, and each block
// is handed its two numbers in its construction table. N is how many blocks the
// loop counts out.
// @each-adds: bytes, mir.constants 2, lir.constants 2
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked, cpp.entries walked
module Top #(parameter int N = 4);
  int six [0:2*N-1];
  int sink [N];
  int lowest [N];
  for (genvar i = 0; i < N; i += 1) begin : g
    initial begin
      sink[i] = six[i*2 +: 2].sum() with (item.index);
      lowest[i] = $left(six[i*2 +: 2]);
    end
  end
endmodule
