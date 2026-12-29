// An inout port joins the nets its connection names (LRM 23.3.3, 23.3.3.7), and
// a connection names them by any net lvalue: a net, a constant select of one, a
// concatenation, or an assignment pattern, each nested in another (LRM 10.11).
// A select may be of a name a modport joins several nets under (LRM 25.5.4), and
// may reach into more than one of them. Drivers on both sides reach every name.
typedef struct packed {
  logic [1:0] high;
  logic low;
} Packed;

typedef struct {
  logic [1:0] first;
  logic last;
} Unpacked;

interface Bus;
  wire [3:0] v;
  wire [4:1] w;
  wire [1:0] elements[2];
  modport joined(inout .p({v, w}), inout .q({elements[1], v[0]}));
endinterface

module Drive #(parameter int WIDTH = 4, parameter logic [WIDTH-1:0] VALUE = 'z)
    (inout wire [WIDTH-1:0] port);
  assign port = VALUE;
endmodule

module Selects #(parameter int AT = 0)(Bus.joined bus);
  // Within the second net, across the two, one bit of the first, and where a
  // parameter places it.
  Drive #(2, 2'b10) second(bus.p[1:0]);
  Drive #(3, 3'b1z0) across(bus.p[4:2]);
  Drive #(1, 1'b1) one(bus.p[7]);
  Drive #(1, 1'b0) placed(bus.p[AT]);
  Drive #(2, 2'b01) element(bus.q[2:1]);
  Drive #(4) nested({bus.p[6:5], bus.p[1:0]});
endmodule

module Give(output wire [3:0] port);
  assign port = 4'b1001;
endmodule

module Take(input wire [3:0] port);
endmodule

// The same selects, of an input and an output port.
module Directed(Bus.joined bus);
  Give give(bus.p[4:1]);
  Take take(bus.p[5:2]);
endmodule

module Array(inout wire port[2]);
  assign port[0] = 1'b1;
endmodule

module TakeArray(input wire [1:0] port[3]);
endmodule

module Arrays(inout wire [1:0] port[2]);
  assign port[0] = 2'b0z;
  assign port[1] = 2'bz1;
endmodule

module OfPacked(inout Packed port);
  assign port.high = 2'b10;
endmodule

module OfUnpacked(inout Unpacked port);
  assign port.first = 2'b01;
endmodule

module Top;
  Bus five();
  Bus six();
  Selects #(5) selects_five(five);
  Selects #(6) selects_six(six);
  Bus seven();
  Directed directed(seven);
  assign five.w[4] = 1'bz;
  assign five.w[3] = 1'b0;

  wire a, b;
  assign b = 1'b0;
  Array array('{a, b});

  wire [1:0] c;
  wire d, e;
  assign c = 2'bz1;
  assign d = 1'b1;
  Arrays arrays('{c, {d, e}});

  // An input takes a value too: a pattern of nets, and an array listing an
  // array's elements and one more (LRM 10.10).
  wire [1:0] elements[2];
  assign elements[0] = 2'b01;
  assign elements[1] = 2'b10;
  TakeArray by_pattern('{c, elements[1], elements[0]});
  TakeArray by_elements({elements, 2'b11});
  TakeArray by_nets({elements, c});

  wire [1:0] high;
  wire low;
  assign low = 1'b1;
  OfPacked of_packed(Packed'{high, low});

  wire [3:0] first;
  wire last;
  assign last = 1'b0;
  OfUnpacked of_unpacked('{first[2:1], last});

  initial begin
    #1;
    // p is {v, w}: second drives w[2:1], across v[0] and w[4:3], one v[3], and
    // placed v[1] in one instance and v[2] in the other.
    if (five.v !== 4'b1z01)
      $fatal(1, "five.v was %b, expected 1z01", five.v);
    if (five.w !== 4'bz010)
      $fatal(1, "five.w was %b, expected z010", five.w);
    if (six.v !== 4'b10z1) $fatal(1, "six.v was %b, expected 10z1", six.v);
    if (five.elements[1] !== 2'b01 || five.elements[0] !== 2'bzz)
      $fatal(1, "elements were %b %b, expected zz 01", five.elements[0],
             five.elements[1]);
    if (selects_five.nested.port !== 4'bz010)
      $fatal(1, "nested saw %b, expected z010", selects_five.nested.port);
    if (selects_five.across.port !== 3'b1z0)
      $fatal(1, "across saw %b, expected 1z0", selects_five.across.port);
    if (seven.v !== 4'bzzz1 || seven.w !== 4'b001z)
      $fatal(1, "seven was %b %b, expected zzz1 001z", seven.v, seven.w);
    if (directed.take.port !== 4'bz100)
      $fatal(1, "take saw %b, expected z100", directed.take.port);

    if (a !== 1'b1 || array.port[1] !== 1'b0)
      $fatal(1, "the array joined %b %b, expected 1 0", a, array.port[1]);
    if (c !== 2'b01 || arrays.port[0] !== 2'b01)
      $fatal(1, "c was %b and %b, expected 01", c, arrays.port[0]);
    if (d !== 1'b1 || e !== 1'b1 || arrays.port[1] !== 2'b11)
      $fatal(1, "d and e were %b %b and %b, expected 1 1 11", d, e,
             arrays.port[1]);
    if ({by_pattern.port[0], by_pattern.port[1], by_pattern.port[2]} !== 6'b01_10_01)
      $fatal(1, "by_pattern saw %b %b %b, expected 01 10 01", by_pattern.port[0],
             by_pattern.port[1], by_pattern.port[2]);
    if ({by_elements.port[0], by_elements.port[1], by_elements.port[2]} !== 6'b01_10_11)
      $fatal(1, "by_elements saw %b %b %b, expected 01 10 11", by_elements.port[0],
             by_elements.port[1], by_elements.port[2]);
    if ({by_nets.port[0], by_nets.port[1], by_nets.port[2]} !== 6'b01_10_01)
      $fatal(1, "by_nets saw %b %b %b, expected 01 10 01", by_nets.port[0],
             by_nets.port[1], by_nets.port[2]);
    if (high !== 2'b10 || of_packed.port !== 3'b101)
      $fatal(1, "high was %b and the structure %b, expected 10 101", high,
             of_packed.port);
    if (first !== 4'bz01z || of_unpacked.port.last !== 1'b0)
      $fatal(1, "first was %b and last %b, expected z01z 0", first,
             of_unpacked.port.last);
    $display("All checks passed");
  end
endmodule
