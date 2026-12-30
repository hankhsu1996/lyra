// A write foreign code makes of a variable is an event for whatever waits on it
// (LRM 38.34, 9.4.2). So a process computes its output again at the next change
// of an input after foreign code has written over that output, and follows an
// input foreign code writes, however many earlier changes of another input left
// the output as it was.
module Top;
  import "DPI-C" context function int put(string name, int value);

  logic clk = 1'b0;
  logic en = 1'b0;
  logic anded, chosen, latched;

  always @(clk or en) anded = clk & en;
  always @(clk or en) if (en) chosen = clk; else chosen = 1'b0;
  assign latched = en && clk;

  int refused = 0;

  task automatic Flip(int times);
    repeat (times) #1 clk = !clk;
    #1;
  endtask

  task automatic Expect(string when_asked, logic want);
    if (anded !== want || chosen !== want || latched !== want)
      $fatal(1, "%s: anded %b, chosen %b, latched %b, expected %b", when_asked,
             anded, chosen, latched, want);
  endtask

  initial begin
    Flip(40);
    Expect("en is 0", 1'b0);

    refused += put("Top.anded", 1);
    refused += put("Top.chosen", 1);
    #1;
    if (anded !== 1'b1 || chosen !== 1'b1)
      $fatal(1, "written: anded %b, chosen %b", anded, chosen);
    Flip(1);
    Expect("clk changed after the outputs were written", 1'b0);

    Flip(41);
    if (clk !== 1'b0) $fatal(1, "clk is %b", clk);
    refused += put("Top.en", 1);
    #1;
    Expect("en was written while clk is 0", 1'b0);
    Flip(1);
    Expect("clk rose under the en written", 1'b1);
    Flip(1);
    Expect("clk fell under the en written", 1'b0);

    refused += put("Top.en", 0);
    Flip(40);
    refused += put("Top.clk", 1);
    #1;
    Expect("clk was written while en is 0", 1'b0);
    refused += put("Top.en", 1);
    #1;
    Expect("en was written after clk was", 1'b1);

    if (refused !== 0) $fatal(1, "%0d writes were refused", refused);
    $display("All checks passed");
  end
endmodule
