// An interface port "shall always be connected to an interface instance or a
// higher level interface port" (LRM 23.3.3.4), and a hierarchical actual "shall
// refer to an interface instance" (LRM 25.3). Lyra takes a name ending in a
// port of any other instance too, and connects the interface instance that port
// stands for. The order the instances are written in decides nothing: each port
// here is connected through one written after it, `through_both` through an
// instance inside another, whose connection comes back to this module.
interface Leaf;
  int v = 3;
endinterface

interface Carrier (Leaf held);
endinterface

module Reader (Leaf q);
  int seen;
  initial #1 seen = q.v;
endmodule

module Middle (Leaf p);
  Reader inner (p);
endmodule

module Outward;
  Carrier carrier (Top.other.held);
endmodule

module Top;
  Leaf one ();
  Leaf two ();
  Reader through_both (outward.carrier.held);
  Outward outward ();
  Reader last (third.held);
  Carrier third (second.held);
  Carrier second (middle.inner.q);
  Middle middle (one);
  Carrier other (behind.held);
  Carrier behind (two);

  initial begin
    one.v = 5;
    two.v = 6;
  end

  final begin
    if (last.seen !== 5) $fatal(1, "last.seen %0d", last.seen);
    if (through_both.seen !== 6) $fatal(1, "through_both.seen %0d", through_both.seen);
    $display("All checks passed");
  end
endmodule
