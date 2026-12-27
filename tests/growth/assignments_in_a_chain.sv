// N pairs of continuous assignments in a chain (LRM 10.3), each reading what
// the one before it writes, through a variable of the pair's own and through an
// element of an array in turn, and one procedure that changes what the first
// reads at time 1, after which the assignments are ranked. Every pair is one
// block of one loop, so a step adds no code, and what the run holds for it is
// two processes, the two waits they build, and the scope and the variable of
// the block. Finding the order the assignments run in walks four things a pair,
// the processes and the lists their waits stand in, and may hold 100 bytes for
// each meanwhile beyond what the run holds once it is done. The size is a
// little past where a table that doubles as it fills has doubled, so the bound
// counts what such a table leaves unused at its most.
// @each-adds: hir.members read, hir.entries walked,
// @each-adds: held.bytes after ranking at most 720 along llvm,
// @each-adds: held.most bytes while ranking at most 1120 along llvm,
// @each-adds: held.most bytes while not ranking at most 720 along llvm
module Top #(parameter int N = 4);
  logic s[N+1];
  for (genvar i = 0; i < N; i++) begin : pair
    logic v;
    assign v = ~s[i];
    assign s[i+1] = ~v;
  end
  initial begin
    s[0] = 0;
    #1 s[0] = 1;
  end
endmodule
