// An attempt is disabled where its disable condition holds at any time from
// its start in the Observed region on (LRM 16.12), and the condition is read
// as it is then, not sampled. A nonblocking write made at the tick lands in
// the NBA region, before Observed (LRM 4.4.2), so the attempt that tick
// begins reads the written value: one that would fail at once is disabled
// where the write sets the condition, and fails where the write clears it.
// That holds whatever the clocking event is: an edge, one under `iff`, any
// change of a variable of any type or of one bit, a named event, or an edge of
// a net (LRM 16.13.1, 9.4.2).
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

  bit one_bit = 0;
  bit gate = 1;
  bit [7:0] narrow = 0;
  bit [99:0] wide = 0;
  real number = 0;
  event named;
  wire net = one_bit;
  logic off = 0;
  int failed[8];
  bit checked = 0;

  by_edge: assert property (@(posedge one_bit) disable iff (off) a)
    else failed[0]++;
  by_gated_edge:
    assert property (@(posedge one_bit iff gate) disable iff (off) a)
    else failed[1]++;
  by_change: assert property (@(narrow) disable iff (off) a)
    else failed[2]++;
  by_wide_change: assert property (@(wide) disable iff (off) a)
    else failed[3]++;
  by_bit_change: assert property (@(narrow[3]) disable iff (off) a)
    else failed[4]++;
  by_real_change: assert property (@(number) disable iff (off) a)
    else failed[5]++;
  by_named_event: assert property (@(named) disable iff (off) a)
    else failed[6]++;
  by_net_edge: assert property (@(posedge net) disable iff (off) a)
    else failed[7]++;

  task tick(bit to);
    one_bit = to;
    narrow = {8{to}};
    wide = {100{to}};
    number = to ? 1.5 : 0.0;
    ->named;
  endtask

  task expect_each_failed(int times);
    foreach (failed[i])
      if (failed[i] !== times)
        $fatal(1, "under event %0d an attempt failed %0d times, expected %0d",
               i, failed[i], times);
  endtask

  initial begin
    #12 tick(1);
    off <= 1;
    #2 expect_each_failed(0);
    tick(0);
    #2 expect_each_failed(0);
    tick(1);
    off <= 0;
    #2 expect_each_failed(1);
    checked = 1;
  end

  final begin
    // The attempts at 5 and 15 are disabled; those at 25 and 35 fail.
    if (passes !== 0) $fatal(1, "held %0d times, expected none", passes);
    if (fails !== 2) $fatal(1, "failed %0d times, expected 2", fails);
    if (first_fail !== 25)
      $fatal(1, "first failed at %0t, expected 25", first_fail);
    if (!checked) $fatal(1, "the other clocking events were not checked");
    $display("All checks passed");
  end
endmodule
