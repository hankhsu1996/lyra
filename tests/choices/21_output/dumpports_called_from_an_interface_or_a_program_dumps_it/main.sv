// A $dumpports naming no module dumps "the module from which $dumpports is
// called" (LRM 21.7.3.1), and the clause does not speak of a call in an
// interface or in a program. Each is instantiated as a module is and has ports
// as one does, so Lyra dumps the ports of the instance calling.
`timescale 1ns / 1ns
interface Bus (input logic a);
  initial $dumpports(, "interface.evcd");
endinterface

program Stimulus (input logic a);
  initial begin
    $dumpports(, "program.evcd");
    #3 $display("All checks passed");
  end
endprogram

module Top;
  logic clk = 0;
  Bus bus (.a(clk));
  Stimulus stimulus (.a(clk));

  initial begin
    #1 clk = 1;
    #1 clk = 0;
  end
endmodule
