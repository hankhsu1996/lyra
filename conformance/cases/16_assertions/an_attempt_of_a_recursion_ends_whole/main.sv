// A recursive property begins another evaluation of itself at every tick (LRM
// 16.12.17), all of them one attempt's. So `$assertkill` (LRM 20.11) and the
// disable condition (LRM 16.12) end them together: none left behind reports
// later, and none is taken for one of an attempt that begins afterwards.
module Top;
  logic clk = 0, a = 1, b = 0, rst = 0;
  int passes = 0, fails = 0;
  always #5 clk = ~clk;

  // It fails two ticks after it begins, and would again at each tick on.
  property Ever;
    a |-> (1 |=> Ever) and (s_nexttime [2] b);
  endproperty
  checked: assert property (@(posedge clk) disable iff (rst) Ever) passes++;
  else fails++;

  function automatic void Expect(int expected);
    if (passes != 0 || fails != expected)
      $fatal(1, "at %0t: %0d passes and %0d fails, expected %0d fails", $time,
             passes, fails, expected);
  endfunction

  // The posedges are at 5, 15, 25 and on.
  initial begin
    #22 Expect(0);
    $assertkill(0, Top.checked);
    #40 Expect(0);
    $asserton(0, Top.checked);
    // The attempt begun at 65 is over before it could fail at 85.
    #9 rst = 1;
    #1 rst = 0;
    #22 Expect(0);
    #2 Expect(1);
    #30 Expect(4);
    $display("All checks passed");
    $finish;
  end
endmodule
