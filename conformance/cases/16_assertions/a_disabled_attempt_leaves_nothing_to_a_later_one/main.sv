// A disable condition that comes true while an attempt is in flight ends that
// attempt, which then answers nothing (LRM 16.12, 16.14.1), and every attempt
// is evaluated on its own suffix of the trace (LRM F.5.3.1). So the attempts that begin after the
// reset answer exactly as though the ended ones had never begun, whatever the
// ended ones were holding: a local variable's value, a match of one side of an
// `intersect`, an iteration count of a repetition, the instances of an
// `always` range, or the ticks of an `until`. A partial match an ended attempt
// left would match where only the ended attempts look, so an assertion that
// fails wherever a later attempt looks would then hold.
module Top;
  logic clk = 0;
  logic rst = 0;
  logic go = 1;
  logic stop = 0;
  logic hit = 0;
  int d = 0, back = 0;

  always #5 clk = ~clk;

  // Ticks k = 0..19 land at 10k + 5. Each value is written at 10k, so tick k
  // samples d = k + 1, back = k - 1 (the d of two ticks before), stop high
  // where k % 3 == 2, and hit high at 5 through 8.
  initial begin
    for (int k = 0; k < 20; k++) begin
      d = k + 1;
      back = k - 1;
      stop = k % 3 == 2;
      hit = k >= 5 && k <= 8;
      #10;
    end
  end

  // The reset is high from 48 to 66: across the ticks at 55 and 65, and in
  // flight for every attempt begun at or before 65 that has not settled by
  // 45.
  initial begin
    #48 rst = 1;
    #18 rst = 0;
  end

  initial #200 $finish;

  property p_local;
    int x;
    disable iff (rst) (1, x = d) |-> ##2 (back == x);
  endproperty

  int local_passes = 0, local_fails = 0;
  int frame_passes = 0, frame_fails = 0;
  int count_passes = 0, count_fails = 0;
  int range_passes = 0, range_fails = 0;
  int until_passes = 0, until_fails = 0;
  int hit_passes = 0, hit_fails = 0;

  a_local: assert property (@(posedge clk) p_local)
      local_passes++;
    else
      local_fails++;
  a_frame: assert property (@(posedge clk) disable iff (rst)
      ((1 ##1 1) intersect (go ##1 go)) |-> go)
      frame_passes++;
    else
      frame_fails++;
  a_count: assert property (@(posedge clk) disable iff (rst)
      (go ##1 go)[*2] |-> go)
      count_passes++;
    else
      count_fails++;
  a_range: assert property (@(posedge clk) disable iff (rst)
      always [0:2] go)
      range_passes++;
    else
      range_fails++;
  a_until: assert property (@(posedge clk) disable iff (rst) go until stop)
      until_passes++;
    else
      until_fails++;
  a_hit: assert property (@(posedge clk) disable iff (rst) go ##2 hit)
      hit_passes++;
    else
      hit_fails++;

  // Of the twenty attempts of each assertion read here, those that overlap
  // the reset are disabled: an attempt settling `span` ticks after it begins
  // at k overlaps it where k <= 6 and k + span >= 5. Every other one holds,
  // those still in flight when the run ends included, since each is weak
  // (F.5.3.1).
  function automatic void check(string name, int passes, int fails,
                                int disabled);
    if (fails !== 0) $fatal(1, "%s failed %0d times, expected none", name,
                            fails);
    if (passes !== 20 - disabled)
      $fatal(1, "%s held %0d times, expected %0d", name, passes,
             20 - disabled);
  endfunction

  final begin
    // Each settles two ticks on, so those begun at 3 through 6 are disabled.
    check("(1, x = d) |-> ##2 (back == x)", local_passes, local_fails, 4);
    // The antecedent matches a tick on, and the consequent holds there.
    check("(1 ##1 1) intersect (go ##1 go) |-> go", frame_passes, frame_fails,
          3);
    // Two iterations of two ticks match three ticks on.
    check("(go ##1 go)[*2] |-> go", count_passes, count_fails, 5);
    check("always [0:2] go", range_passes, range_fails, 4);
    // Each settles at the first tick from its own where stop holds: those
    // begun at 3, 4 and 5 at 5, and the one begun at 6 at 8.
    check("go until stop", until_passes, until_fails, 4);
    // Only the attempts begun at 3 through 6, all disabled, look at hit two
    // ticks on while it is high. Every other one that settles fails, and the
    // two begun at 18 and 19 are still waiting when the run ends.
    if (hit_passes !== 2 || hit_fails !== 14)
      $fatal(1, "go ##2 hit held %0d and failed %0d times, expected 2 and 14",
             hit_passes, hit_fails);
    $display("All checks passed");
  end
endmodule
