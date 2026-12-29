// A value change dump writes a name declared under an escaped identifier as a
// hierarchical name writes it (LRM 5.6.1, 23.6), a variable's and a port's as
// much as a scope's, so `row[2]` declared under one name is not read as bit 2
// of `row`. LRM 21.7.2 has a reference be an identifier and does not say how an
// escaped one is spelled.
`timescale 1ns / 1ns
package \pk+ ;
  logic held = 1'b0;
endpackage

module Leaf(input logic \in+ );
  logic \row[2] = 1'b1;
  logic [3:0] row = 4'h0;
  if (1) begin : \block+
    logic [1:0] \begin = 2'h2;
  end
endmodule

module Top;
  logic drive = 1'b0;
  Leaf leaf (.\in+ (drive));
  initial begin
    $dumpfile("names.vcd");
    $dumpvars(0, leaf, \pk+ ::held);
    $dumpports(leaf, "ports.evcd");
    #1 drive = 1'b1;
    #1 $display("All checks passed");
  end
endmodule
