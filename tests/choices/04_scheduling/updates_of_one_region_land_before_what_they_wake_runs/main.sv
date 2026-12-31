// Nonblocking updates move into the active region together, and a process the
// first of them wakes may run between two of them (LRM 4.5, 4.7). Lyra makes
// every one of them first. So where one updates an input of a process and a later
// one its output, the process runs after both and writes its output again,
// however many earlier changes of the input left the output as it was.
module Top;
  logic x = 1'b0, en = 1'b0, y;

  always @(x or en) y = x & en;

  initial begin
    repeat (40) #1 x = !x;
    #1 x <= !x;
    y <= 1'b1;
    #1 if (y !== 1'b0) $fatal(1, "y was %b, expected 0", y);
    $display("All checks passed");
  end
endmodule
