// `wait_order` suspends its process until the listed events are triggered from
// left to right, or one still to come is triggered ahead of its turn, which
// fails it (LRM 15.5.4). An event already passed may be triggered again. The
// first event may be satisfied by its triggered state. The outcome is settled
// by the triggers themselves, so events triggered one after another by one
// process, with nothing run between them, are in order all the same.
module Top;
  typedef enum {WAITING, PASSED, FAILED} outcome_t;

  class holder;
    event done;
    function new();
      done = new_event();
    endfunction
    static function event new_event();
      event made;
      return made;
    endfunction
  endclass

  event a, b, c;
  event list[3];
  int failures = 0;

  function automatic void expect_outcome(string what, outcome_t got, outcome_t want);
    if (got != want) begin
      $display("%s: %s, expected %s", what, got.name(), want.name());
      failures++;
    end
  endfunction

  task automatic await_three(output outcome_t outcome);
    outcome = WAITING;
    wait_order (a, b, c) outcome = PASSED; else outcome = FAILED;
  endtask

  initial begin
    automatic outcome_t outcome;
    automatic holder h = new;
    automatic int passes = 0;

    // Across time, the first and the second triggered again once passed.
    fork
      await_three(outcome);
      begin
        #1 -> a;
        #1 -> a;
        #1 -> b;
        #1 -> a;
        #1 -> b;
        #1 expect_outcome("before the last", outcome, WAITING);
        -> c;
        #1 expect_outcome("across time", outcome, PASSED);
      end
    join

    // In one go, with nothing run between the triggers.
    #1 fork
      await_three(outcome);
      begin
        #1;
        -> a;
        -> b;
        -> c;
      end
    join
    expect_outcome("in one go", outcome, PASSED);

    // One skipped, and the last first.
    #1 fork
      await_three(outcome);
      begin
        #1;
        -> a;
        -> c;
        -> b;
      end
    join
    expect_outcome("one skipped", outcome, FAILED);
    #1 fork
      await_three(outcome);
      #1 -> c;
    join
    expect_outcome("the last first", outcome, FAILED);

    // What is triggered after the outcome does not change it.
    #1 fork
      await_three(outcome);
      begin
        #1;
        -> b;
        -> a;
        -> b;
        -> c;
      end
    join
    expect_outcome("settled once", outcome, FAILED);

    // The first event's triggered state counts.
    #1 -> a;
    fork
      await_three(outcome);
      begin
        #1 -> b;
        #1 -> c;
      end
    join
    expect_outcome("first already triggered", outcome, PASSED);

    // One event, triggered already: the process goes on in the same step.
    #1 -> a;
    outcome = WAITING;
    wait_order (a) outcome = PASSED;
    expect_outcome("one event", outcome, PASSED);

    // The events are those named where the wait began, and lie anywhere.
    #1 outcome = WAITING;
    fork
      wait_order (list[0], h.done) outcome = PASSED; else outcome = FAILED;
      begin
        automatic event was = h.done;
        #1 h.done = c;
        -> c;
        -> list[0];
        #1 expect_outcome("reassigned", outcome, WAITING);
        -> was;
      end
    join
    expect_outcome("elements and members", outcome, PASSED);

    // A nonblocking trigger is a trigger where it lands.
    #1 fork
      await_three(outcome);
      begin
        #1;
        ->> b;
        -> a;
        #1 -> c;
      end
    join
    expect_outcome("nonblocking", outcome, PASSED);

    // Each time it is reached it begins at the first event.
    #1 fork
      repeat (3) begin
        wait_order (a, b) passes++; else passes = -100;
        #1;
      end
      repeat (3) begin
        #1 -> a;
        -> b;
        #1;
      end
    join
    if (passes != 3) begin
      $display("reached again: %0d passes, expected 3", passes);
      failures++;
    end

    // Left by a disable, it runs neither arm.
    #1 outcome = WAITING;
    fork : left
      wait_order (a, b) outcome = PASSED; else outcome = FAILED;
      begin
        #1 -> a;
        #1 disable left;
      end
    join
    -> b;
    #1 expect_outcome("disabled", outcome, WAITING);

    if (failures != 0) $fatal(1, "%0d checks failed", failures);
    $display("All checks passed");
  end
endmodule
