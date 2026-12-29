// A name a modport joins nets under is a vector (LRM 25.5.4), and a select of
// it stands wherever a select of a net does, so it connects to a port (LRM
// 23.3.3): an input port reads the bits selected and an output port drives
// them, whichever nets those bits lie in, and the bits the select leaves out
// are untouched.
interface Bus;
  wire  [3:0] high, low;
  logic [3:0] high_value = 4'h0, low_value = 4'h0;
  wire  [3:0] driven_high, driven_low;

  assign high = high_value;
  assign low = low_value;

  modport view(input .read({high, low}), output .written({driven_high, driven_low}));
endinterface

module Copies(input wire [3:0] from, output wire [3:0] to);
  assign to = from;
endmodule

module CopiesOne(input wire from, output wire to);
  assign to = from;
endmodule

module Connects(Bus.view bus);
  Copies    both(.from(bus.read[5:2]), .to(bus.written[5:2]));
  CopiesOne one(.from(bus.read[7]), .to(bus.written[0]));
endmodule

module Top;
  Bus bus ();
  Connects connects(bus);

  initial begin
    bus.high_value = 4'b1010;
    bus.low_value = 4'b0111;
    #1;
    if ({bus.driven_high, bus.driven_low} !== 8'bzz10_01z1)
      $fatal(1, "the ports drove %b", {bus.driven_high, bus.driven_low});
    bus.high_value = 4'b0001;
    #1;
    if ({bus.driven_high, bus.driven_low} !== 8'bzz01_01z0)
      $fatal(1, "a change reached %b", {bus.driven_high, bus.driven_low});
    $display("All checks passed");
  end
endmodule
