// A port joining several names is an entry for each in a port dump (LRM
// 21.7.4.2), whether an ANSI or a non-ANSI header declares it. The standard's
// one example gives the port no name of its own, and it does not say which name
// the entries of a port given one carry. Lyra writes the port's name on each,
// since the reference is defined as the "identifier indicating the port name".
`timescale 1ns / 1ns
module Ansi(input .pair({high, low}), input .none(), input .last(whole));
  logic high;
  logic [3:0] low;
  logic whole;
endmodule

module NonAnsi(.pair({high, low}), .none(), .last(whole));
  input high;
  input [3:0] low;
  input whole;
endmodule

module Top;
  Ansi ansi(.pair(5'b1_0101), .none(), .last(1'b0));
  NonAnsi non_ansi(.pair(5'b1_0101), .none(), .last(1'b0));

  initial begin
    $dumpports(ansi, "ansi.evcd");
    $dumpports(non_ansi, "non_ansi.evcd");
    #1 $display("All checks passed");
  end
endmodule
