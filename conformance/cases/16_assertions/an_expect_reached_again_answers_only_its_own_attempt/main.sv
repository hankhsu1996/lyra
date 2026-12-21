// Each time a process reaches an expect statement, it starts a single attempt
// of its own at the next tick and waits for that attempt's answer (LRM 16.17).
// A process that stops waiting -- its block disabled (LRM 9.6.2) -- ends the
// attempt it waited on, whatever that attempt held: a local variable's value
// (LRM 16.10), the ticks still to come, or an answer of disabled (LRM 16.12).
// So when the statement is reached again, by that process or another, the new
// attempt answers as though the ended one had never begun, and an answer the
// last attempt gave is never the next one's.
module Top;
  logic clk = 0;
  logic rst = 0;
  int d = 0;

  always #5 clk = ~clk;

  // Ticks land at 10k - 5 for k = 1, 2, ..., and tick k samples d = k - 1.
  always @(posedge clk) d <= d + 1;

  // The reset is high from 7 to 8, between the ticks at 5 and 15.
  initial begin
    #7 rst = 1;
    #1 rst = 0;
  end

  initial #100 $finish;

  // Holds where d has grown by `k` two ticks after its first tick.
  property ahead(int k);
    int x;
    (1, x = d) ##2 x + k == d;
  endproperty

  task automatic check(int k, output bit held, output time at);
    expect (@(posedge clk) ahead(k)) held = 1;
      else held = 0;
    at = $time;
  endtask

  task automatic guarded(output time at);
    expect (@(posedge clk) disable iff (rst) 1'b1 ##1 1'b1);
    at = $time;
  endtask

  // Reached at 0, the first attempt saves d = 0 at 5 and would fail at 25;
  // its block is disabled at 12. Reached again at 12, the statement's next
  // attempt saves d = 1 at 15 and holds at 35, and the one reached after it
  // saves d = 4 at 45 and fails at 65.
  bit abandoned_went_on = 0;
  bit second_held = 0;
  time second_at = -1;
  bit third_held = 1;
  time third_at = -1;
  initial begin
    begin : abandoned
      bit held;
      time at;
      check(3, held, at);
      abandoned_went_on = 1;
    end
    check(2, second_held, second_at);
    check(3, third_held, third_at);
  end
  initial #12 disable abandoned;

  // Reached at 0, the first attempt starts at 5 and is disabled at 7, so it
  // never answers, and its block is disabled at 20. Reached again at 20 by
  // another process, the statement's next attempt starts at 25 and holds at
  // 35.
  bit stuck_went_on = 0;
  time unstuck_at = -1;
  initial begin : stuck
    time at;
    guarded(at);
    stuck_went_on = 1;
  end
  initial begin
    #20 disable stuck;
    guarded(unstuck_at);
  end

  final begin
    if (abandoned_went_on !== 0)
      $fatal(1, "the process went on past an expect whose block was disabled");
    if (second_held !== 1 || second_at !== 35)
      $fatal(1, "the second reach held %0d at %0t, expected 1 at 35",
             second_held, second_at);
    if (third_held !== 0 || third_at !== 65)
      $fatal(1, "the third reach held %0d at %0t, expected 0 at 65",
             third_held, third_at);
    if (stuck_went_on !== 0)
      $fatal(1, "the process went on past a disabled attempt");
    if (unstuck_at !== 35)
      $fatal(1, "the reach after a disabled attempt went on at %0t", unstuck_at);
    $display("All checks passed");
  end
endmodule
