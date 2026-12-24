// A recursive property may pass its formal arguments on in another order (LRM
// 16.12.17, Restriction 4), and each step reads the actuals as they are ordered
// there. Its instances may order them differently, and the property then
// requires what every one of them does.
module Top;
  logic clk = 0;
  logic a = 0, b = 0, c = 0;
  logic a_late = 0;
  logic p = 0, q = 0, r = 0;
  int tick = -1;

  always #5 clk = ~clk;

  // Tick k = 0..8 lands at 10k + 5, and each value is written at 10k, so the
  // tick reads it sampled. One of a, b and c is high at each tick, in turn, and
  // `a_late` is `a` but for tick 6. At tick 1 only q is high, and at tick 2
  // only p and r.
  initial begin
    for (int k = 0; k < 9; k++) begin
      tick = k;
      a = k % 3 == 0;
      b = k % 3 == 1;
      c = k % 3 == 2;
      a_late = k % 3 == 0 && k != 6;
      p = k != 1;
      q = k != 2;
      r = k != 1;
      #10;
    end
    $finish;
  end

  property in_turn(first, second, third);
    first and nexttime in_turn(second, third, first);
  endproperty

  property both_orders(first, second, third);
    first and nexttime both_orders(second, third, first)
        and nexttime both_orders(second, first, third);
  endproperty

  int turn_failed = 0, late_failed_at = -1, late_failures = 0;
  int both_failed = 0, swapped_failed_at = -1, swapped_failures = 0;

  initial begin
    assert property (@(posedge clk) in_turn(a, b, c))
    else turn_failed++;
  end
  initial begin
    assert property (@(posedge clk) in_turn(a_late, b, c))
    else begin
      late_failures++;
      late_failed_at = tick;
    end
  end

  // Tick 1 reads the second actual, and tick 2 the first and the third. Every
  // one of them is high from tick 3 on.
  initial begin
    assert property (@(posedge clk) both_orders(p, q, r))
    else both_failed++;
  end
  initial begin
    assert property (@(posedge clk) both_orders(q, p, r))
    else begin
      swapped_failures++;
      swapped_failed_at = tick;
    end
  end

  final begin
    if (turn_failed !== 0) $fatal(1, "in turn: %0d failures", turn_failed);
    if (late_failures !== 1 || late_failed_at !== 6)
      $fatal(1, "late: %0d failures, last at %0d", late_failures, late_failed_at);
    if (both_failed !== 0) $fatal(1, "both orders: %0d failures", both_failed);
    if (swapped_failures !== 1 || swapped_failed_at !== 1)
      $fatal(1, "swapped: %0d failures, last at %0d", swapped_failures, swapped_failed_at);
    $display("All checks passed");
  end
endmodule
