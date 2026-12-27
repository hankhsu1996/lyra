// A process that waits twice on each pass of a loop is reached at whichever of
// its waits it stands at. Disabling the block the wait lies in ends the block
// there, tasks it called included, and the process goes on after it (LRM
// 9.6.2). Killing the process ends it, and suspending it holds it until it is
// resumed (LRM 9.7): resumed at an event control it waits for the next event,
// and resumed at a condition it goes on where the condition is true by then.
// Coming back from either wait discards the deferred reports the process had
// pending (LRM 16.4.2).
//
// Many other processes would wait on the same clock but stand at a condition,
// which one of them passes near the end, and change none of this. A process
// killed in the time step that lets it go on does not outlive that step.
module Top;
  localparam int IdleCount = 99;

  logic clk;
  logic enable;
  logic nested_enable;
  logic late_enable;
  logic settling;
  logic first;
  logic second;
  logic [IdleCount-1:0] idle_enable;

  int condition_passes;
  int clock_passes;
  int nested_passes;
  int killed_condition_passes;
  int killed_clock_passes;
  int held_passes;
  int idle_passes;
  int after_condition;
  int after_clock;
  int after_nested;
  int queued_runs;
  int reports;
  int waits_passed;

  process killed_at_condition;
  process killed_at_clock;
  process held;
  process queued;

  initial begin
    begin : at_condition
      forever begin
        wait (enable);
        @(posedge clk);
        condition_passes++;
      end
    end
    after_condition++;
  end

  initial begin
    begin : at_clock
      forever begin
        wait (enable);
        @(posedge clk);
        clock_passes++;
      end
    end
    after_clock++;
  end

  task automatic await_enable();
    wait (nested_enable);
  endtask

  task automatic await_clock();
    @(posedge clk);
  endtask

  task automatic one_pass();
    await_enable();
    await_clock();
  endtask

  initial begin
    begin : in_tasks
      forever begin
        one_pass();
        nested_passes++;
      end
    end
    after_nested++;
  end

  initial begin
    killed_at_condition = process::self();
    forever begin
      wait (late_enable);
      @(posedge clk);
      killed_condition_passes++;
    end
  end

  initial begin
    killed_at_clock = process::self();
    forever begin
      wait (enable);
      @(posedge clk);
      killed_clock_passes++;
    end
  end

  initial begin
    held = process::self();
    forever begin
      wait (enable);
      @(posedge clk);
      held_passes++;
    end
  end

  for (genvar i = 0; i < IdleCount; i++) begin : idle
    initial
      forever begin
        wait (idle_enable[i]);
        @(posedge clk);
        idle_passes++;
      end
  end

  initial begin
    queued = process::self();
    wait (settling);
    queued_runs++;
  end

  // Each failing assertion leaves a report pending as the process waits, and
  // the process comes back in the same time step, before the report matures.
  function automatic void report();
    reports++;
  endfunction

  initial begin
    #1;
    assert #0 (0) else report();
    wait (first);
    waits_passed++;
    assert #0 (0) else report();
    @(second);
    waits_passed++;
  end

  initial begin
    first = 0;
    second = 0;
    #1;
    #0 first = 1;
    #0 second = 1;
  end

  initial begin
    clk = 0;
    enable = 0;
    nested_enable = 0;
    late_enable = 0;
    settling = 0;
    idle_enable = '0;

    #5 enable = 1;
    nested_enable = 1;
    #5 clk = 1;
    #5 clk = 0;
    #5 clk = 1;
    #5 clk = 0;

    // Every process with its condition true stands at the clock here.
    held.suspend();
    killed_at_clock.kill();
    disable at_clock;
    disable in_tasks;
    #5 clk = 1;
    #5 clk = 0;
    #5 held.resume();
    #5 enable = 0;
    #5 clk = 1;
    #5 clk = 0;

    // And at its condition here.
    held.suspend();
    killed_at_condition.kill();
    disable at_condition;
    #5 enable = 1;
    late_enable = 1;
    #5 held.resume();
    #5 clk = 1;
    #5 clk = 0;
    #5 idle_enable[7] = 1;
    #5 clk = 1;
    #5 clk = 0;

    #5 settling = 1;
    queued.kill();
  end

  final begin
    if (condition_passes !== 4 || after_condition !== 1)
      $fatal(1, "disabled at a condition: %0d passes and went on %0d times",
             condition_passes, after_condition);
    if (clock_passes !== 2 || after_clock !== 1)
      $fatal(1, "disabled at the clock: %0d passes and went on %0d times",
             clock_passes, after_clock);
    if (nested_passes !== 2 || after_nested !== 1)
      $fatal(1, "disabled inside a task: %0d passes and went on %0d times",
             nested_passes, after_nested);
    if (killed_condition_passes !== 0)
      $fatal(1, "killed at a condition: %0d passes, expected 0",
             killed_condition_passes);
    if (killed_clock_passes !== 2)
      $fatal(1, "killed at the clock: %0d passes, expected 2",
             killed_clock_passes);
    if (held_passes !== 5)
      $fatal(1, "suspended at each wait: %0d passes, expected 5",
             held_passes);
    if (idle_passes !== 1)
      $fatal(1, "one of %0d idle processes let go on: %0d passes, expected 1",
             IdleCount, idle_passes);
    if (queued_runs > 1 || !(queued.status() inside {process::KILLED,
                                                     process::FINISHED}))
      $fatal(1, "killed as it was let go on: ran %0d times", queued_runs);
    if (waits_passed !== 2 || reports !== 0)
      $fatal(1, "%0d reports survived %0d waits, expected 0 and 2", reports,
             waits_passed);
    $display("All checks passed");
  end
endmodule
