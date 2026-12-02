// A clocking block updates its samples as its clocking event is processed
// (LRM 14.13), and a process reading a clockvar in that time step without
// waiting on the block may read the old sample or the new one: the clause's
// own example calls that a race. Lyra takes the samples as the event occurs,
// inside the write that makes it occur, so a process that runs after that
// write reads the new sample, even one scheduled to run before the clock rose.
// This case holds Lyra to that.
module Top;
  bit clk;
  bit x;
  logic [3:0] d = 0;
  logic [3:0] seen;

  clocking cb @(posedge clk);
    input d;
  endclocking

  always @(x) seen = cb.d;

  initial begin
    #3 d = 7;
    // The change of x schedules the reader before the clock rises.
    #2 x = 1;
    clk = 1;
    #1;
    if (seen !== 4'd7) $fatal(1, "seen was %0d, expected 7", seen);
    $display("All checks passed");
  end
endmodule
