// An interface port is an identifier of the module that declares it, so a
// hierarchical name passes one as it passes an instance (LRM 23.6, 25.3) and
// goes on in the instance connected there: from the module holding the
// instance, from a scope further up, from the module itself by its own name,
// from an instance inside it by that name (LRM 23.8), and from a module
// standing elsewhere. Such a name connects a port as well, and where the
// interface it reaches is itself connected so, or is connected inside another
// instance, the order the instances are written in decides nothing.
interface Leaf;
  int v = 3;
endinterface

interface Carrier (Leaf held);
endinterface

module Reader (Leaf q);
  int seen;
  initial #1 seen = q.v;
endmodule

module Deep;
  int seen;
  initial #1 seen = Inner.q.v;
endmodule

module Inner (Leaf q);
  Deep deep ();
endmodule

module Middle (Leaf p);
  int by_child;
  int by_own_name;
  Inner inner (p);
  initial begin
    #1 by_child = inner.q.v;
    by_own_name = Middle.p.v;
  end
endmodule

module Elsewhere;
  int seen;
  initial #1 seen = Top.middle.inner.q.v;
endmodule

module Outward;
  Carrier carrier (Top.other.held);
endmodule

module Top;
  int by_path;
  int by_block;
  Leaf one ();
  Leaf two ();
  Elsewhere elsewhere ();
  // Each of these is connected through one written after it, `through_both`
  // through an instance inside another whose connection comes back to this
  // module.
  Reader through_both (outward.carrier.held);
  Outward outward ();
  Reader last (third.held);
  Carrier third (second.held);
  Carrier second (middle.inner.q);
  Reader in_block (blk.carrier.held);
  Middle middle (one);
  if (1) begin : blk
    Carrier carrier (other.held);
  end
  Carrier other (behind.held);
  Carrier behind (two);

  initial begin
    one.v = 5;
    two.v = 6;
    #1 by_path = middle.inner.q.v;
    by_block = blk.carrier.held.v;
  end

  final begin
    if (by_path !== 5) $fatal(1, "by_path %0d", by_path);
    if (by_block !== 6) $fatal(1, "by_block %0d", by_block);
    if (middle.by_child !== 5) $fatal(1, "by_child %0d", middle.by_child);
    if (middle.by_own_name !== 5) $fatal(1, "by_own_name %0d", middle.by_own_name);
    if (middle.inner.deep.seen !== 5) $fatal(1, "deep.seen %0d", middle.inner.deep.seen);
    if (elsewhere.seen !== 5) $fatal(1, "elsewhere.seen %0d", elsewhere.seen);
    if (last.seen !== 5) $fatal(1, "last.seen %0d", last.seen);
    if (in_block.seen !== 6) $fatal(1, "in_block.seen %0d", in_block.seen);
    if (through_both.seen !== 6) $fatal(1, "through_both.seen %0d", through_both.seen);
    $display("All checks passed");
  end
endmodule
