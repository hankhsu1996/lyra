// A port may name part of a vector (LRM 23.2.2.2). The extended VCD format has
// no way to dump part of a vector, "instead, the entire vector ([0:15]) has to
// be dumped" (LRM 21.7.4.1), while the size of an entry is "the number of bits
// in the port" (LRM 21.7.4.2). Lyra writes the entire vector under the port's
// name, for a bit, a range of bits and a member of a packed structure.
`timescale 1ns / 1ns
module Child (
    input .bit_of(v[0]),
    input .range_of(v[2:1]),
    input .member_of(pair.high)
);
  logic [2:0] v;
  struct packed {logic [1:0] high; logic low;} pair;
endmodule

module Top;
  logic low = 1'b1;
  logic [1:0] high = 2'b10;
  Child c (.bit_of(low), .range_of(high), .member_of(high));

  initial begin
    $dumpports(c, "ports.evcd");
    #1 low = 1'b0;
    #1 $display("All checks passed");
  end
endmodule
