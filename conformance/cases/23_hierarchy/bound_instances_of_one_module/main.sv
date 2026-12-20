// An instance a bind directive inserts is an instance of its module under the
// parameter values the directive gives it, its connections read in the scope
// it is bound into (LRM 23.11). Instances placed by several directives with
// the same values each keep their own connections and their own state, in
// every target the directives reach; one given other values elaborates under
// those, down to the generate blocks and the instances inside it; an instance
// written in the target with the same values as a bound one keeps its own state
// beside it; a bound instance whose code reaches upward by a hierarchical name
// finds the target it was bound into (LRM 23.8); and a bound interface instance
// holds its own variables.
module Inner #(parameter int W = 8) (input logic [W-1:0] x, output int seen);
  assign seen = int'(x);
endmodule

module Probe #(parameter int W = 8, parameter bit Wide = 1'b0) (
    input logic [W-1:0] x
);
  int got = -1;
  int width = W;
  int seen;

  Inner #(W) inner (.x(x), .seen(seen));

  if (Wide) begin : g
    int marker = 2;
  end else begin : g
    int marker = 1;
  end

  initial #1 got = int'(x);
endmodule

module Up;
  int found = -1;

  initial #1 found = Leaf.tag;
endmodule

interface Bus;
  int value = 7;
endinterface

module Leaf #(parameter int Tag = 0);
  logic [7:0] a, b;
  logic [3:0] c, d;
  int tag = Tag;

  Probe #(.W(4), .Wide(1'b1)) own (.x(d));
endmodule

module Top;
  Leaf #(.Tag(10)) l1 ();
  Leaf #(.Tag(20)) l2 ();

  initial begin
    l1.a = 8'd3;
    l1.b = 8'd4;
    l1.c = 4'd5;
    l1.d = 4'd9;
    l2.a = 8'd6;
    l2.b = 8'd7;
    l2.c = 4'd8;
    l2.d = 4'd2;
  end

  final begin
    if (l1.p1.got !== 3 || l1.p2.got !== 4)
      $fatal(1, "l1.p1 saw %0d and l1.p2 %0d", l1.p1.got, l1.p2.got);
    if (l2.p1.got !== 6 || l2.p2.got !== 7)
      $fatal(1, "l2.p1 saw %0d and l2.p2 %0d", l2.p1.got, l2.p2.got);
    if (l1.p1.inner.seen !== 3 || l2.p2.inner.seen !== 7)
      $fatal(1, "an inner instance saw %0d and %0d", l1.p1.inner.seen,
             l2.p2.inner.seen);
    if (l1.p1.width !== 8 || l1.p1.g.marker !== 1)
      $fatal(1, "l1.p1 has width %0d and marker %0d", l1.p1.width,
             l1.p1.g.marker);
    if (l1.p3.got !== 5 || l1.p3.width !== 4 || l1.p3.g.marker !== 2)
      $fatal(1, "l1.p3 saw %0d with width %0d and marker %0d", l1.p3.got,
             l1.p3.width, l1.p3.g.marker);
    if (l2.p3.got !== 8) $fatal(1, "l2.p3 saw %0d", l2.p3.got);
    if (l1.own.got !== 9 || l2.own.got !== 2)
      $fatal(1, "l1.own saw %0d and l2.own %0d", l1.own.got, l2.own.got);
    if (l1.up.found !== 10 || l2.up.found !== 20)
      $fatal(1, "l1.up found %0d and l2.up %0d", l1.up.found, l2.up.found);
    if (l1.bus.value !== 7 || l2.bus.value !== 7)
      $fatal(1, "a bound interface holds %0d and %0d", l1.bus.value,
             l2.bus.value);
    $display("All checks passed");
  end
endmodule

bind Leaf Probe p1 (.x(a));
bind Leaf Probe p2 (.x(b));
bind Leaf Probe #(.W(4), .Wide(1'b1)) p3 (.x(c));
bind Leaf Up up ();
bind Leaf Bus bus ();
