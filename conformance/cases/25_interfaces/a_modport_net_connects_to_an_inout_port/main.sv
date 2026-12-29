// A net a modport lists as `inout` is the interface's own net (LRM 25.5), and
// one the modport writes an expression for is the part the expression names
// (LRM 25.5.4), or the parts, where it is a concatenation. Connected to an
// `inout` port, either is merged with the net inside the instance into one
// simulated net (LRM 23.3.3.7), so a driver on any side meets the drivers on
// the others and every name shows what they resolve to.
interface Bus;
  wire [3:0] data;
  wire [3:0] split;
  wire [1:0] far;
  wire       near;
  wire       ready;

  modport device(
      inout data,
      inout .low(split[1:0]),
      inout .high(split[3:2]),
      inout .both({far, near}),
      inout ready
  );
endinterface

module Pad (
    inout wire w,
    input logic en,
    input logic d
);
  assign w = en ? d : 1'bz;
endmodule

module Nibble (
    inout wire [3:0] w,
    input logic [3:0] d
);
  assign w = d;
endmodule

module Pair (
    inout wire [1:0] w,
    input logic [1:0] d
);
  assign w = d;
endmodule

module Three (
    inout wire [2:0] w,
    input logic [2:0] d
);
  assign w = d;
endmodule

module Device (
    Bus.device bus,
    input logic [3:0] d,
    input logic en
);
  Nibble whole (.w(bus.data), .d(d));
  Pair low (.w(bus.low), .d(2'bz1));
  Pair high (.w(bus.high), .d(2'b0z));
  Three three (.w(bus.both), .d(3'b1z0));
  Pad one (.w(bus.ready), .en(en), .d(1'b1));
endmodule

// Part of a name the modport lists is the same part of its net, whichever
// module the port reaches it from.
module Beside (
    Bus.device bus,
    input logic en
);
  Pad listed (.w(bus.data[1]), .en(en), .d(1'b1));
  Pad written (.w(bus.low[1]), .en(en), .d(1'b0));
endmodule

module Top;
  Bus bus ();
  logic [3:0] d = 4'bzzz0;
  logic en = 1'b0;

  Device device (.bus(bus), .d(d), .en(en));
  Beside beside (.bus(bus), .en(1'b1));
  assign bus.data = 4'b10zz;
  assign bus.split[2] = 1'b1;
  assign bus.far[0] = 1'b1;

  logic [3:0] data_seen = 'x;
  logic [3:0] split_seen = 'x;
  logic [2:0] both_seen = 'x;
  logic ready_off = 'x;
  logic ready_on = 'x;
  logic ready_inside = 'x;

  initial begin
    #1;
    data_seen = bus.data;
    split_seen = bus.split;
    both_seen = {bus.far, bus.near};
    ready_off = bus.ready;
    en = 1'b1;
    #1;
    ready_on = bus.ready;
    ready_inside = device.one.w;
  end

  final begin
    if (data_seen !== 4'b1010)
      $fatal(1, "the net listed whole was %b, expected 1010", data_seen);
    if (split_seen !== 4'b0101)
      $fatal(1, "the net two expressions divide was %b, expected 0101", split_seen);
    if (both_seen !== 3'b110)
      $fatal(1, "the nets one expression joins were %b, expected 110", both_seen);
    if (ready_off !== 1'bz)
      $fatal(1, "the net nothing drives was %b, expected z", ready_off);
    if (ready_on !== 1'b1 || ready_inside !== 1'b1)
      $fatal(1, "the net the pad drives was %b outside and %b inside, expected 1",
             ready_on, ready_inside);
    $display("All checks passed");
  end
endmodule
