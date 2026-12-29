// An instance of a named sequence behaves as the flattened sequence, the body
// of the declaration written where the instance stands (LRM 16.8). So a match
// item's $dumpports naming no module, which dumps "the module from which
// $dumpports is called" (LRM 21.7.3.1), is called from the module whose
// assertion names the sequence, whether a package declares the sequence or
// another instance does. The standard does not say it of the task itself.
`timescale 1ns / 1ns
package Sequences;
  sequence held(x);
    (x, $dumpports(, "package_sequence.evcd"));
  endsequence
endpackage

module Declaring (input logic unused);
  sequence held(x);
    (x, $dumpports(, "instance_sequence.evcd"));
  endsequence
endmodule

module FromPackage (input logic clk);
  cover property (@(posedge clk) Sequences::held(1'b1));
endmodule

module FromInstance (input logic clk);
  cover property (@(posedge clk) Top.declaring.held(1'b1));
endmodule

module Top;
  logic clk = 0;
  Declaring declaring (.unused(1'b0));
  FromPackage from_package (.clk(clk));
  FromInstance from_instance (.clk(clk));

  initial begin
    #1 clk = 1;
    #1 clk = 0;
    #1 $display("All checks passed");
  end
endmodule
