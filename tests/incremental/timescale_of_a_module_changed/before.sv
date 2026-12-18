// @remakes: $root Top
//
// The time unit a module is compiled under changes, and nothing else. A delay
// the module writes counts in its time unit (LRM 3.14.2), so its code means
// something else although no statement of it changed.

`timescale 1ns / 1ps

module Top;
  initial begin
    #1;
    $display("%0t", $realtime);
  end
endmodule
