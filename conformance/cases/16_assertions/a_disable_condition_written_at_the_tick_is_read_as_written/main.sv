// An attempt is disabled where its disable condition holds at any time from
// its start in the Observed region on (LRM 16.12), and the condition is read
// as it is then, not sampled. A nonblocking write made at the tick lands in
// the NBA region, before Observed (LRM 4.4.2), so the attempt that tick
// begins reads the written value: one that would fail at once is disabled
// where the write sets the condition, and fails where the write clears it.
module Top;
  logic clk = 0;
  logic rst = 0;
  logic a = 0;
  int n = 0;

  always #5 clk = ~clk;

  // Ticks 1 to 4 land at 5, 15, 25 and 35. The condition is set at the first
  // and cleared at the third.
  always @(posedge clk) begin
    n++;
    if (n == 1) rst <= 1;
    if (n == 3) rst <= 0;
  end

  initial #40 $finish;

  int passes = 0, fails = 0;
  time first_fail = 0;

  p: assert property (@(posedge clk) disable iff (rst) a)
      passes++;
    else begin
      if (fails == 0) first_fail = $time;
      fails++;
    end

  final begin
    // The attempts at 5 and 15 are disabled; those at 25 and 35 fail.
    if (passes !== 0) $fatal(1, "held %0d times, expected none", passes);
    if (fails !== 2) $fatal(1, "failed %0d times, expected 2", fails);
    if (first_fail !== 25)
      $fatal(1, "first failed at %0t, expected 25", first_fail);
    $display("All checks passed");
  end
endmodule
