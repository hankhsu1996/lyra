// Which runs first of two processes active at once is the tool's to choose (LRM
// 4.7). Lyra runs one that a change wakes ahead of one that what a third process
// computes from that change wakes. So the process below has run, after both of
// its inputs changed, by the time the other writes over its output, and nothing
// runs it again, however many earlier changes of one input left the output as it
// was.
module Top;
  logic x = 1'b0, first = 1'b0, second = 1'b0;
  logic y, follows;

  always @(x or first or second) y = x & first & second;
  assign follows = first ^ second;
  always @(follows) if (follows) y = 1'b1;

  initial begin
    repeat (40) #1 x = !x;
    #1 x = !x;
    first = 1'b1;
    #1 if (y !== 1'b1) $fatal(1, "with the first, y was %b, expected 1", y);

    // One more, so that `x` ends at 1 here as well.
    first = 1'b0;
    repeat (41) #1 x = !x;
    #1 x = !x;
    second = 1'b1;
    #1 if (y !== 1'b1) $fatal(1, "with the second, y was %b, expected 1", y);
    $display("All checks passed");
  end
endmodule
