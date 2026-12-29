// Which triggers count for a `wait_order`, where LRM 15.5.4 leaves it open. It
// has the events still to come "untriggered at this point", without saying
// whether a trigger made before the wait began, or one that passed an earlier
// place of the same event, makes one triggered. To Lyra neither does: only the
// first event is asked for its triggered state, as the clause says, and any
// other place in the list is passed or failed by a trigger the wait hears, one
// trigger for one place. So an event listed twice, or named by two variables
// (LRM 15.5.5.1), is triggered twice.
//
// LRM 9.7 has a process stopped from outside hear nothing, and once resumed
// wait on, carrying on at once where a wait condition has become true. To Lyra
// the first event's triggered state is such a condition, asked again then, and
// what was triggered later in the list meanwhile was not heard.
//
// LRM 15.5.5.2 leaves waiting on a null event undefined. To Lyra it is never
// triggered.
module Top;
  typedef enum {WAITING, PASSED, FAILED} outcome_t;

  event a, b, merged;
  event nothing = null;
  int failures = 0;

  function automatic void expect_outcome(string what, outcome_t got, outcome_t want);
    if (got != want) begin
      $display("%s: %s, expected %s", what, got.name(), want.name());
      failures++;
    end
  endfunction

  initial begin
    automatic outcome_t outcome;
    automatic process waiting;

    #1 -> b;
    outcome = WAITING;
    fork
      wait_order (a, b) outcome = PASSED; else outcome = FAILED;
      begin
        #1 -> a;
        #1 expect_outcome("second already triggered", outcome, WAITING);
        -> b;
      end
    join
    expect_outcome("second triggered again", outcome, PASSED);

    #1 outcome = WAITING;
    fork
      wait_order (a, b, a) outcome = PASSED; else outcome = FAILED;
      begin
        #1;
        -> a;
        -> b;
        #1 expect_outcome("listed twice, once", outcome, WAITING);
        -> a;
      end
    join
    expect_outcome("listed twice", outcome, PASSED);

    #1 merged = a;
    outcome = WAITING;
    fork
      wait_order (a, merged) outcome = PASSED; else outcome = FAILED;
      begin
        #1 -> a;
        #1 expect_outcome("merged, once", outcome, WAITING);
        -> merged;
      end
    join
    expect_outcome("merged", outcome, PASSED);

    // The first event is triggered while the process is stopped, and the
    // process resumed in the same time step.
    #1 outcome = WAITING;
    fork
      begin
        waiting = process::self();
        wait_order (a, b) outcome = PASSED; else outcome = FAILED;
      end
      begin
        #1 waiting.suspend();
        -> a;
        waiting.resume();
        #1 -> b;
      end
    join
    expect_outcome("first triggered while stopped", outcome, PASSED);

    // The second is, out of turn, and not heard.
    #1 outcome = WAITING;
    fork
      begin
        waiting = process::self();
        wait_order (a, b) outcome = PASSED; else outcome = FAILED;
      end
      begin
        #1 waiting.suspend();
        -> b;
        waiting.resume();
        #1 expect_outcome("second triggered while stopped", outcome, WAITING);
        -> a;
        -> b;
      end
    join
    expect_outcome("both triggered once resumed", outcome, PASSED);

    #1 outcome = WAITING;
    fork : on_null
      wait_order (a, nothing) outcome = PASSED; else outcome = FAILED;
      begin
        #1 -> a;
        -> nothing;
        #1 disable on_null;
      end
    join
    expect_outcome("null", outcome, WAITING);

    if (failures != 0) $fatal(1, "%0d checks failed", failures);
    $display("All checks passed");
  end
endmodule
