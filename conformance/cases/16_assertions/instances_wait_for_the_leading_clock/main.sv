// An instance of a procedural assertion matures in the Observed region of the
// time step it is queued in, and its evaluation begins there where the leading
// clock ticks in that step, or at the next tick where it does not (LRM
// 16.14.6). However many wait, each begins at that tick with what it saved.
// Until then it is no evaluation: `disable iff` has none to end (LRM 16.12)
// and the end of the run none to settle, and `$assertkill` does not reach what
// has matured (LRM 20.11).
program Later(output logic late);
  // The Reactive region is past the Observed region an instance matures in, so
  // a clock it raises ticks later in the same time step (LRM 24.3.1).
  initial begin
    late = 0;
    #20 late = 1;
    #5 late = 0;
    // The run ends once every program is over (LRM 24.3), so this one waits.
    wait (0);
  end
endprogram

module Top;
  typedef int times_t[$];
  logic clk = 0;
  logic other = 0;
  logic ask = 0;
  logic off = 0;
  logic yes = 1;
  logic never = 0;
  logic late;
  Later later(late);

  int between[$];
  int many = 0;
  int many_sum = 0;
  int two_clocks[$];
  int in_step[$];
  int at_late[$];
  int after_tick[$];
  int disabled[$];
  int unwaited = 0;
  bit checked = 0;

  // Queued at 2 and 4, neither a tick, and at 10, a tick.
  always @(posedge ask) begin
    automatic int at = int'($time);
    p_between: assert property (@(posedge clk) never)
      else between.push_back(at * 100 + int'($time));
    p_two: assert property (@(posedge clk) yes ##1 @(posedge other) never)
      else two_clocks.push_back(at * 100 + int'($time));
    p_disabled: assert property (@(posedge clk) disable iff (off) yes ##1 never)
      else disabled.push_back(at * 100 + int'($time));
    p_unwaited: cover property (@(posedge never) yes) unwaited++;
    p_strong: assert property (@(posedge never) strong(##1 yes))
      else unwaited++;
  end

  // Many at once.
  initial begin
    #3;
    for (int k = 0; k < 200; k++)
      p_many: assert property (@(posedge clk) yes |=> k < 0) many = many - 1000;
        else begin
          many++;
          many_sum += k;
        end
  end

  // Queued in the step its clock ticks in, by a process that runs after the
  // tick, and in one whose clock ticks only once it has matured.
  always @(posedge clk) begin
    #0;
    if ($time == 10)
      p_in_step: assert property (@(posedge clk) never)
        else in_step.push_back(int'($time));
  end
  initial begin
    #20 p_late: assert property (@(posedge late) never)
      else at_late.push_back(int'($time));
  end

  // Queued by what the program wakes, once the clock that ticks in the same
  // time step has been and gone.
  always @(posedge late) begin
    p_after: assert property (@(posedge clk) never)
      else after_tick.push_back(int'($time));
  end

  // Holding from 5 to 6, ahead of the first tick, while the instances queued at
  // 2 and 4 wait for it.
  initial begin
    #5 off = 1;
    #1 off = 0;
  end

  initial begin
    #2 ask = 1;
    #1 ask = 0;
    #1 ask = 1;
    #1 ask = 0;
    #5 ask = 1;
    clk = 1;
    #2 other = 1;
    #3 clk = 0;
    ask = 0;
    #5 clk = 1;
    #5 clk = 0;
    #5;
    if (between != times_t'{210, 410, 1010})
      $fatal(1, "begun between ticks: %p", between);
    if (many != 200 || many_sum != 19900)
      $fatal(1, "many: %0d, sum %0d", many, many_sum);
    if (two_clocks != times_t'{212, 412, 1012})
      $fatal(1, "with two clocks: %p", two_clocks);
    if (disabled != times_t'{220, 420, 1020})
      $fatal(1, "with a disable condition: %p", disabled);
    if (in_step != times_t'{10}) $fatal(1, "in the step of a tick: %p", in_step);
    if (at_late != times_t'{20}) $fatal(1, "ahead of a late tick: %p", at_late);
    if (after_tick != times_t'{20})
      $fatal(1, "after the tick of its step: %p", after_tick);
    checked = 1;
    $finish;
  end

  final begin
    if (!checked) $fatal(1, "ended ahead of the checks");
    if (unwaited != 0) $fatal(1, "%0d answered with no tick", unwaited);
    $display("All checks passed");
  end
endmodule
