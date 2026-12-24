// @measure: run
// @work: round
//
// Foreign code reaching the design by name (LRM 38.21): a round looks up one
// instance, one variable, one member of a structure and one name that names
// nothing, each among 512 of its kind. With its sibling, which differs only
// in how many each is among, this says whether finding a name costs what is
// beside it.
`define EIGHT(p) p``0, p``1, p``2, p``3, p``4, p``5, p``6, p``7
`define SIXTY_FOUR(p) \
  `EIGHT(p``0), `EIGHT(p``1), `EIGHT(p``2), `EIGHT(p``3), \
  `EIGHT(p``4), `EIGHT(p``5), `EIGHT(p``6), `EIGHT(p``7)
`define ALL(p) \
  `SIXTY_FOUR(p``0), `SIXTY_FOUR(p``1), `SIXTY_FOUR(p``2), \
  `SIXTY_FOUR(p``3), `SIXTY_FOUR(p``4), `SIXTY_FOUR(p``5), \
  `SIXTY_FOUR(p``6), `SIXTY_FOUR(p``7)

module Leaf;
endmodule

module Top;
  import "DPI-C" context function int look(
      string a, string b, string c, string d, int times);

  Leaf u[0:511] ();
  int `ALL(v);
  struct {
    int `ALL(m);
  } s;

  int rounds;
  initial begin
    if (!$value$plusargs("work=%d", rounds)) rounds = 1000;
    $display("names done: found=%0d, rounds=%0d",
             look("Top.u[511]", "Top.v777", "Top.s.m777", "Top.none", rounds),
             rounds);
  end
endmodule
