// @measure: run
// @work: round
//
// Foreign code reaching the design by name (LRM 38.21): a round looks up one
// instance, one variable, one member of a structure and one name that names
// nothing, each among five of its kind. With its sibling, which differs only
// in how many each is among, this says whether finding a name costs what is
// beside it.
module Leaf;
endmodule

module Top;
  import "DPI-C" context function int look(
      string a, string b, string c, string d, int times);

  Leaf u[0:4] ();
  int v0, v1, v2, v3, v4;
  struct {
    int m0, m1, m2, m3, m4;
  } s;

  int rounds;
  initial begin
    if (!$value$plusargs("work=%d", rounds)) rounds = 1000;
    $display("names done: found=%0d, rounds=%0d",
             look("Top.u[4]", "Top.v4", "Top.s.m4", "Top.none", rounds),
             rounds);
  end
endmodule
