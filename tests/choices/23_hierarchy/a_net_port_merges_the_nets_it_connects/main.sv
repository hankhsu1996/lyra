// LRM 23.3.3.7 permits the nets on both sides of a port to be merged into one
// simulated net, and LRM 23.3.3.1 permits a port used against its declared
// direction to be coerced to inout; neither requires it. Lyra merges every
// input or output port whose two sides are nets position for position: the
// port is a net in the child, the connection is a net, a constant select of
// one or a concatenation of those, the two cover equally many positions, every
// net on both sides states the same net type (LRM Table 23-1), a `trireg`
// storing at the same charge (LRM 6.6.4), and a net type resolves what each
// holds (LRM 6.7.1). Such a port then connects as an inout does, so every
// driver on either side meets the others at the strength it was driven at,
// whether the connection names its net directly, through an interface or by a
// hierarchical name, and a force by either name is a force of the one net (LRM
// 10.6.2), which a release by the other ends and a second release finds
// nothing left to end. Every other input or output is the continuous
// assignment LRM 23.3.3 states. This case holds Lyra to that.
typedef struct {
  logic a;
  logic b;
} pair_t;

interface Bus;
  wire w;
endinterface

module Holder;
  wire h;
endmodule

module WeakOut (
    output wire o
);
  assign (weak0, weak1) o = 1'b1;
endmodule

module WeakIn (
    input wire i
);
  assign (weak0, weak1) i = 1'b1;
endmodule

module WeakPair (
    output wire [1:0] o
);
  assign (weak0, weak1) o = 2'b11;
endmodule

module WeakGate (
    output wire o,
    input logic en
);
  bufif1 (weak0, weak1) g (o, 1'b1, en);
endmodule

module TriOut (
    output tri o
);
  assign (weak0, weak1) o = 1'b1;
endmodule

module SmallChargeOut (o);
  output o;
  trireg (small) o;
  assign (weak0, weak1) o = 1'b1;
endmodule

module MediumChargeOut (o);
  output o;
  trireg o;
  assign (weak0, weak1) o = 1'b1;
endmodule

module WeakWatched (
    output wire o
);
  assign (weak0, weak1) o = 1'b1;
  logic last;
  always @(o) last = o;
endmodule

module HighOut (
    output wire [1:0] o
);
  assign o[1] = 1'b1;
endmodule

module PassOut (
    output wire o
);
  WeakOut inner (.o(o));
endmodule

module Narrow (
    output wire [3:0] o
);
  assign o = 4'b0101;
endmodule

module Carried (
    output wire [3:0] o
);
  logic [3:0] x = 4'h1;
  assign o = x;
endmodule

module Loop (
    input wire [1:0] i,
    output wire [1:0] o
);
  assign o = i;
endmodule

module Notted (
    input wire [1:0] i,
    output wire [1:0] o
);
  assign o = ~i;
endmodule

module Leaf (
    input [3:0] in
);
endmodule

module Mid (
    input [3:0] in
);
  Leaf leaf (.in(in));
endmodule

module Top;
  // A weak driver in the child meets a strong one in the parent.
  wire out_fought;
  WeakOut out_side (.o(out_fought));
  assign out_fought = 1'b0;

  // An input driven from inside the child reaches the parent's net.
  wire in_alone;
  wire in_fought;
  WeakIn in_quiet (.i(in_alone));
  WeakIn in_side (.i(in_fought));
  assign in_fought = 1'b0;

  // A part of a net and a concatenation of nets merge position by position.
  wire [3:0] parted;
  WeakPair part_side (.o(parted[2:1]));
  assign parted[1] = 1'b0;
  wire high, low;
  WeakPair concat_side (.o({high, low}));
  assign low = 1'b0;

  // So do an element of an unpacked array of nets and a member of a net of an
  // unpacked structure.
  wire element_of[2];
  WeakOut element_side (.o(element_of[0]));
  assign element_of[0] = 1'b0;
  wire pair_t member_of;
  WeakOut member_side (.o(member_of.a));
  assign member_of.a = 1'b0;

  // A `tri` is a `wire` by another name, and a `trireg` with no charge named
  // stores at medium, so each merges with a net declared the other way.
  wire tri_spelled;
  TriOut tri_side (.o(tri_spelled));
  assign tri_spelled = 1'b0;
  trireg (medium) same_charge;
  MediumChargeOut same_charge_side (.o(same_charge));
  assign same_charge = 1'b0;

  // A net named twice in a concatenation is one net at both positions, so the
  // two positions of the port merged with it are one net too.
  wire twice;
  HighOut doubled (.o({twice, twice}));

  // Each element of an instance array merges its own part of the net.
  wire [1:0] spread;
  WeakOut elements[1:0] (.o(spread));
  assign spread[0] = 1'b0;

  // A gate's weak output, and a port handed on through another level.
  logic gate_en = 1'b1;
  wire gated;
  WeakGate gate_side (.o(gated), .en(gate_en));
  assign (pull0, pull1) gated = 1'b0;
  wire deep;
  PassOut pass (.o(deep));
  assign deep = 1'b0;

  // A net reached through an interface, and one reached by a hierarchical
  // name, merge as a net named directly does.
  Bus bus ();
  WeakOut through_interface (.o(bus.w));
  assign bus.w = 1'b0;
  Holder holder ();
  WeakOut through_name (.o(holder.h));
  assign holder.h = 1'b0;

  // A variable, an expression, a cast of a net, a net of another width and a
  // `trireg` storing at another charge are no merge, so each is the continuous
  // assignment: the child's weak driver meets a strong one, a net read through
  // a cast is not driven from inside the child, and the narrower port is
  // extended onto every position of the net.
  trireg (medium) other_charge;
  SmallChargeOut other_charge_side (.o(other_charge));
  assign other_charge = 1'b0;
  logic held = 1'b0;
  WeakIn from_variable (.i(held));
  logic a = 1'b0, b = 1'b1;
  WeakIn from_expression (.i(a & b));
  wire cast_alone;
  WeakIn from_cast (.i(1'(cast_alone)));
  wire [7:0] wide;
  Narrow narrow (.o(wide));

  // A force by either name of a merged net is a force of the one net, so it
  // shows under both names, and a release by either name ends it.
  logic [3:0] t = 4'b0011;
  Mid nested (.in(t));
  logic [3:0] inner_seen_outer, released_by_inner;

  initial begin
    #1;
    force nested.in = 4'b1001;
    #1;
    force nested.leaf.in = 4'b0110;
    #1;
    inner_seen_outer = nested.in;
    release nested.leaf.in;
    #1;
    released_by_inner = nested.in;
  end

  // The same of an output whose one driver carries a variable of the child's:
  // forced whole by the parent's name and in part by the child's, while the
  // variable moves underneath.
  wire [3:0] carried;
  Carried carry (.o(carried));
  logic [3:0] carried_forced, child_forced, carried_released;
  logic [3:0] carried_part_forced, carried_part_held, carried_part_released;

  initial begin
    #1;
    force carried = 4'hf;
    #1;
    carried_forced = carried;
    child_forced = carry.o;
    carry.x = 4'h3;
    #1;
    release carried;
    #1;
    carried_released = carry.o;
    force carry.o[1:0] = 2'b00;
    #1;
    carried_part_forced = carried;
    carry.x = 4'h7;
    #1;
    carried_part_held = carried;
    release carry.o[1:0];
    #1;
    carried_part_released = carried;
  end

  // Both ports of a child merged with one net, whose one driver in the child
  // reads that net by its other name: forced by one name, released by the
  // other, then released again.
  wire [1:0] looped;
  Loop loop (.i(looped), .o(looped));
  logic [1:0] looped_forced, looped_released, looped_again;

  initial begin
    #1;
    force loop.i = 2'b01;
    #1;
    looped_forced = looped;
    release loop.o;
    #1;
    looped_released = looped;
    release loop.i;
    #1;
    looped_again = looped;
  end

  // A merged net driven from both sides, waited on by the child's name: the
  // child sees each value it takes, and a force by the child's name shows
  // under the parent's.
  logic fight = 1'b0;
  wire watched;
  WeakWatched watch_side (.o(watched));
  assign watched = fight;
  logic watched_free, watched_seen_free, watched_forced, watched_released;

  initial begin
    #1;
    fight = 1'bz;
    #1;
    watched_free = watched;
    watched_seen_free = watch_side.last;
    force watch_side.o = 1'b0;
    #1;
    watched_forced = watched;
    release watch_side.o;
    #1;
    watched_released = watch_side.last;
  end

  // The one driver of a merged net computes its value inside the child, and a
  // force by the parent's name covers the child's name too.
  logic [1:0] notted_in = 2'b01;
  wire [1:0] notted;
  Notted notter (.i(notted_in), .o(notted));
  logic [1:0] notted_forced, notted_released;

  initial begin
    #1;
    force notted = 2'b00;
    #1;
    notted_forced = notter.o;
    release notted;
    #1;
    notted_released = notter.o;
  end

  final begin
    if (out_fought !== 1'b0 || out_side.o !== 1'b0)
      $fatal(1, "an output's weak 1 against a strong 0 was %b %b, expected 0",
             out_fought, out_side.o);
    if (in_alone !== 1'b1)
      $fatal(1, "an input's weak driver left the parent's net at %b, expected 1",
             in_alone);
    if (in_fought !== 1'b0 || in_side.i !== 1'b0)
      $fatal(1, "an input's weak 1 against a strong 0 was %b %b, expected 0",
             in_fought, in_side.i);
    if (parted !== 4'bz10z)
      $fatal(1, "parted was %b, expected z10z", parted);
    if (high !== 1'b1 || low !== 1'b0)
      $fatal(1, "the concatenation was %b %b, expected 1 0", high, low);
    if (element_of[0] !== 1'b0 || element_side.o !== 1'b0)
      $fatal(1, "an element of an array of nets was %b %b, expected 0",
             element_of[0], element_side.o);
    if (member_of.a !== 1'b0 || member_side.o !== 1'b0)
      $fatal(1, "a member of a structure net was %b %b, expected 0",
             member_of.a, member_side.o);
    if (tri_spelled !== 1'b0 || tri_side.o !== 1'b0)
      $fatal(1, "a tri port on a wire was %b %b, expected 0", tri_spelled,
             tri_side.o);
    if (same_charge !== 1'b0 || same_charge_side.o !== 1'b0)
      $fatal(1, "a trireg port of the same charge was %b %b, expected 0",
             same_charge, same_charge_side.o);
    if (other_charge !== 1'bx || other_charge_side.o !== 1'b1)
      $fatal(1, "a trireg port of another charge was %b %b, expected x 1",
             other_charge, other_charge_side.o);
    if (twice !== 1'b1 || doubled.o !== 2'b11)
      $fatal(1, "a net named twice was %b, its port %b, expected 1 and 11",
             twice, doubled.o);
    if (spread !== 2'b10) $fatal(1, "spread was %b, expected 10", spread);
    if (gated !== 1'b0)
      $fatal(1, "a weak gate against a pull 0 was %b, expected 0", gated);
    if (deep !== 1'b0 || pass.inner.o !== 1'b0)
      $fatal(1, "a port handed on was %b %b, expected 0", deep, pass.inner.o);
    if (bus.w !== 1'b0 || through_interface.o !== 1'b0)
      $fatal(1, "a net through an interface was %b %b, expected 0", bus.w,
             through_interface.o);
    if (holder.h !== 1'b0 || through_name.o !== 1'b0)
      $fatal(1, "a net by a hierarchical name was %b %b, expected 0", holder.h,
             through_name.o);
    if (held !== 1'b0 || from_variable.i !== 1'b0)
      $fatal(1, "an input from a variable was %b %b, expected 0 0", held,
             from_variable.i);
    if (from_expression.i !== 1'b0)
      $fatal(1, "an input from an expression was %b, expected 0",
             from_expression.i);
    if (cast_alone !== 1'bz || from_cast.i !== 1'b1)
      $fatal(1, "an input from a cast of a net was %b %b, expected z 1",
             cast_alone, from_cast.i);
    if (wide !== 8'b00000101)
      $fatal(1, "a narrower output was %b on the wider net, expected 00000101",
             wide);
    if (inner_seen_outer !== 4'b0110)
      $fatal(1, "a force by the inner name showed %b outside, expected 0110",
             inner_seen_outer);
    if (released_by_inner !== 4'b0011)
      $fatal(1, "a release by the inner name left %b, expected 0011",
             released_by_inner);
    if (carried_forced !== 4'hf || child_forced !== 4'hf)
      $fatal(1, "a force by the parent's name showed %h %h, expected f f",
             carried_forced, child_forced);
    if (carried_released !== 4'h3)
      $fatal(1, "a release by the parent's name left %h, expected 3",
             carried_released);
    if (carried_part_forced !== 4'h0 || carried_part_held !== 4'h4)
      $fatal(1, "a force of part showed %h then %h, expected 0 then 4",
             carried_part_forced, carried_part_held);
    if (carried_part_released !== 4'h7)
      $fatal(1, "a release of part by the child's name left %h, expected 7",
             carried_part_released);
    if (looped_forced !== 2'b01 || loop.o !== 2'b01)
      $fatal(1, "a force by the input's name showed %b %b, expected 01 01",
             looped_forced, loop.o);
    if (looped_released !== 2'b01 || looped_again !== 2'b01)
      $fatal(1, "a net driving itself showed %b, then %b, once released",
             looped_released, looped_again);
    if (watched_free !== 1'b1 || watched_seen_free !== 1'b1 ||
        watched_forced !== 1'b0 || watched_released !== 1'b1)
      $fatal(1, "a merged net of two drivers was %b %b %b %b, expected 1 1 0 1",
             watched_free, watched_seen_free, watched_forced, watched_released);
    if (notted_forced !== 2'b00 || notted_released !== 2'b10 ||
        notted !== 2'b10)
      $fatal(1, "a force by the parent's name showed %b in the child, then %b %b",
             notted_forced, notted_released, notted);
    $display("All checks passed");
  end
endmodule
