// A net connected to two ports (LRM 23.3.3.7), nets an alias makes one (LRM
// 10.11) and a variable two `ref` ports name are each one storage under two
// names. What is written under one is an input of whatever reads the other,
// which follows it (LRM 10.3.2, 9.2.2.2), also where the value written and the
// one worked out from it are worked out from the same inputs, whichever of the
// two the source writes first.
module ReaderFirst (input wire x, inout wire [3:0] in, inout wire [3:0] out,
                    output wire y);
  assign y = &{in[2:0], x};
  assign out = {in[2:0], x};
endmodule

module WriterFirst (input wire x, inout wire [3:0] in, inout wire [3:0] out,
                    output wire y);
  assign out = {in[2:0], x};
  assign y = &{in[2:0], x};
endmodule

module Aliased (input wire x, output wire [3:0] shown, output wire y);
  wire [3:0] in, out;
  alias in = out = shown;
  assign y = &{in[2:0], x};
  assign out = {in[2:0], x};
endmodule

module ByReference (input logic x, ref logic [3:0] in, ref logic [3:0] out,
                    output logic [1:0] y);
  always_comb y = {^in, x};
  always_comb out = {3'b0, x} | (in & 4'b0);
endmodule

module Top;
  logic x = 0;
  wire [3:0] reader_first, writer_first, aliased;
  wire [2:0] y;
  logic [3:0] by_reference = 0;
  logic [1:0] z;
  ReaderFirst r (x, reader_first, reader_first, y[0]);
  WriterFirst w (x, writer_first, writer_first, y[1]);
  Aliased a (x, aliased, y[2]);
  ByReference b (x, by_reference, by_reference, z);

  initial begin
    for (int i = 0; i < 6; i++) begin
      #1 x = ~x;
      #1;
      if (reader_first !== {4{x}} || y[0] !== x)
        $fatal(1, "reader first, x=%b: %b %b", x, reader_first, y[0]);
      if (writer_first !== {4{x}} || y[1] !== x)
        $fatal(1, "writer first, x=%b: %b %b", x, writer_first, y[1]);
      if (aliased !== {4{x}} || y[2] !== x)
        $fatal(1, "aliased, x=%b: %b %b", x, aliased, y[2]);
      if (by_reference !== {3'b0, x} || z !== {x, x})
        $fatal(1, "by reference, x=%b: %b %b", x, by_reference, z);
    end
    $display("All checks passed");
  end
endmodule
