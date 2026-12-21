// process::self() returns a handle to the process making the call, so two
// calls from one process name the same process, and a process asking about
// itself while executing is RUNNING -- the state of a process that is running
// rather than waiting in a blocking statement (LRM 9.7). Each parallel
// statement of a fork-join block is a process of its own (LRM 9.5), so a
// branch calling self() gets a handle to itself and not to its parent.
//
// A concurrent assertion's action runs in the Reactive region once an
// attempt's outcome selects it, while no procedure is executing (LRM 16.14.1),
// and a deferred assertion's action runs once its report matures, in the
// region after the one that reached it (LRM 16.4), so each run is an execution
// of its own: self() names it and not the procedure, it is RUNNING as it asks,
// and a handle an earlier run took names that run's process, which finished.
module Top;
  int running_self, same_handle, distinct_handles;

  process outer;
  process branch;

  bit clk;
  int runs;
  process first_run, second_run;
  int second_running, second_same, runs_distinct, first_finished;

  process deferred_run;
  int deferred_running;

  function automatic void note_deferred_run();
    deferred_run = process::self();
    deferred_running = (deferred_run.status() == process::RUNNING);
  endfunction

  assert property (@(posedge clk) 1) begin
    runs++;
    if (runs == 1) begin
      first_run = process::self();
    end else begin
      second_run = process::self();
      second_running = (second_run.status() == process::RUNNING);
      second_same = (process::self() == second_run);
      runs_distinct = (second_run != first_run);
      first_finished = (first_run.status() == process::FINISHED);
    end
  end

  initial begin
    outer = process::self();
    running_self = (outer.status() == process::RUNNING);
    same_handle = (process::self() == outer);
    fork
      branch = process::self();
    join
    distinct_handles = (branch != outer);
    assert #0 (1) note_deferred_run();
    #1 clk = 1;
    #1 clk = 0;
    #1 clk = 1;
  end

  final begin
    if (running_self !== 1)
      $fatal(1, "running_self was %0d, expected 1", running_self);
    if (same_handle !== 1)
      $fatal(1, "same_handle was %0d, expected 1", same_handle);
    if (distinct_handles !== 1)
      $fatal(1, "distinct_handles was %0d, expected 1", distinct_handles);
    if (runs !== 2) $fatal(1, "the action ran %0d times, expected 2", runs);
    if (second_running !== 1)
      $fatal(1, "an action asking about itself was not RUNNING");
    if (second_same !== 1)
      $fatal(1, "two calls of self() in one action named two processes");
    if (runs_distinct !== 1)
      $fatal(1, "two runs of an action named one process");
    if (first_finished !== 1)
      $fatal(1, "an earlier run of an action had not finished");
    if (deferred_run == null || deferred_run == outer)
      $fatal(1, "a deferred action did not run as a process of its own");
    if (deferred_running !== 1)
      $fatal(1, "a deferred action asking about itself was not RUNNING");
    if (deferred_run.status() != process::FINISHED)
      $fatal(1, "a deferred action's process had not finished");
    $display("All checks passed");
  end
endmodule
