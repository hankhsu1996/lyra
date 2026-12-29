// The objects a design's foreign half asks questions of: a scope of each kind,
// a variable, a net, and a typespec with what it is made of (LRM 37.10 to
// 37.28).
package P;
  int held;
endpackage

module Leaf #(parameter int N = 1);
endmodule

module Top;
  import "DPI-C" context function void ask();

  typedef struct {
    int first = 3;
    int second;
  } pair_t;

  Leaf one ();
  Leaf several[2] ();
  Leaf set_later ();
  Leaf #(5) set_here ();
  defparam set_later.N = 7;

  int count = 5;
  logic [3:0] bits;
  pair_t pair;
  wire [3:0] net;

  initial begin : block
    int inner;
    ask();
  end
endmodule
