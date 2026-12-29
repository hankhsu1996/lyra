// A modport expression may name a member of a structure or a union (LRM 25.5.4).
// The name stands for that member: a write reaches the member and leaves its
// neighbours alone, a read gives the member's value with the member's own
// signedness (LRM 7.2.1), and a wait on the name wakes for a change of the
// member and of nothing else. The member may be of a packed or an unpacked
// structure, of an element of an array, of another member, or of a net, and it
// may be selected from in turn.
typedef struct packed {
  logic signed [3:0] level;
  logic [3:0] tag;
} Packed;

typedef struct {
  logic [7:0] count;
  Packed inner;
  logic [7:0] items[2];
} Unpacked;

typedef union packed {
  logic [7:0] whole;
  Packed parts;
} Either;

typedef union {
  int number;
  Packed pair;
} Overlaid;

interface Bus;
  Packed p = '0;
  Unpacked u = '{count: 8'h00, inner: 8'h00, items: '{8'h11, 8'h22}};
  Either e = 8'hf0;
  Overlaid o;
  Packed list[2] = '{8'h12, 8'h34};
  wire Packed n;
  bit clk;

  assign (pull0, pull1) n = 8'h2f;

  modport drive(
    output .level(p.level),
    output .count(u.count),
    output .deep(u.inner.tag),
    output .item(u.items[1]),
    output .half(e.parts.tag),
    output .number(o.number),
    output .second(list[1].level),
    output .pair({p.tag, u.inner.level})
  );
  modport watch(
    input clk,
    input .level(p.level),
    input .tag(p.tag),
    input .deep(u.inner.tag),
    input .count(u.count),
    input .low(u.count[3:0]),
    input .number(o.number),
    input .second(list[1].level),
    input .net_level(n.level),
    input .net_bit(n.level[1])
  );
endinterface

module Drives(Bus.drive bus);
  initial begin
    #1;
    bus.level = -4'sd3;
    bus.count = 8'h5a;
    bus.deep <= 4'h7;
    bus.item = 8'hc3;
    bus.half = 4'h6;
    bus.number = 77;
    bus.second = -4'sd2;
    #3;
    bus.pair = 8'h94;
  end
endmodule

module Watches(Bus.watch bus);
  int level_changes = 0;
  int tag_changes = 0;
  int count_changes = 0;
  int widened = 0;
  int widened_second = 0;
  int held = 0;
  string strength = "unset";

  always @(bus.level) level_changes++;
  always @(bus.tag) tag_changes++;
  always @(bus.count) count_changes++;
  assert property (@(posedge bus.clk) bus.deep == 4'h7) held++; else;

  initial begin
    #2;
    widened = bus.level;
    widened_second = bus.second;
    if (bus.count !== 8'h5a || bus.low !== 4'ha)
      $fatal(1, "count was %h and low %h, expected 5a and a", bus.count,
             bus.low);
    if (bus.number !== 77)
      $fatal(1, "number was %0d, expected 77", bus.number);
    if (bus.net_level !== 4'sd2)
      $fatal(1, "net_level was %0d, expected 2", bus.net_level);
    strength = $sformatf("%v", bus.net_bit);
  end
endmodule

module Top;
  Bus bus();
  Drives drives(bus);
  Watches watches(bus);
  virtual Bus.drive handle = bus;

  initial begin
    #3;
    if (bus.p !== 8'hd0) $fatal(1, "p was %h, expected d0", bus.p);
    if (bus.u.inner !== 8'h07)
      $fatal(1, "inner was %h, expected 07", bus.u.inner);
    if (bus.u.items[0] !== 8'h11 || bus.u.items[1] !== 8'hc3)
      $fatal(1, "items were %h %h, expected 11 c3", bus.u.items[0],
             bus.u.items[1]);
    if (bus.e.whole !== 8'hf6) $fatal(1, "e was %h, expected f6", bus.e);
    if (bus.list[0] !== 8'h12 || bus.list[1] !== 8'he4)
      $fatal(1, "list was %h %h, expected 12 e4", bus.list[0], bus.list[1]);
    if (watches.widened !== -3 || watches.widened_second !== -2)
      $fatal(1, "the levels widened to %0d and %0d, expected -3 and -2",
             watches.widened, watches.widened_second);
    if (watches.strength != "Pu1")
      $fatal(1, "the strength was '%s', expected Pu1", watches.strength);

    #2;
    if (bus.p !== 8'hd9 || bus.u.inner !== 8'h47)
      $fatal(1, "the pair wrote %h %h, expected d9 47", bus.p, bus.u.inner);
    if (watches.level_changes !== 1)
      $fatal(1, "level changed %0d times, expected 1", watches.level_changes);
    if (watches.tag_changes !== 1)
      $fatal(1, "tag changed %0d times, expected 1", watches.tag_changes);
    if (watches.count_changes !== 1)
      $fatal(1, "count changed %0d times, expected 1", watches.count_changes);

    handle.level = 4'sd1;
    handle.item = 8'h3c;
    #1;
    if (bus.p !== 8'h19 || bus.u.items[1] !== 8'h3c)
      $fatal(1, "the handle wrote %h %h, expected 19 3c", bus.p,
             bus.u.items[1]);
    bus.clk = 1;
    bus.u.inner.tag = 4'h0;
    #1;
    if (watches.held !== 1)
      $fatal(1, "the assertion held %0d times, expected 1", watches.held);
    $display("All checks passed");
  end
endmodule
