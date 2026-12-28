// `state` is an enumeration the class `process` declares (LRM 9.7), so a design
// declares variables, parameters, members and typedefs of it as of any other
// enumeration. A variable of it holds what `status()` answers and compares with
// each member, starts at the default initial value of its base type `int` (LRM
// 6.8), and has the methods (LRM 6.19.5), the checked cast (LRM 6.19.4) and the
// `%p` text (LRM 21.2.1.7) of an enumeration.
module Top;
  typedef process::state alias_t;
  typedef struct {
    process::state held;
    int beside;
  } record_t;

  localparam process::state FromParameter = process::SUSPENDED;

  class Holder;
    process::state held;
  endclass

  process::state unset;
  process::state seen = process::KILLED;
  process::state elements[2];
  alias_t aliased;
  record_t recorded;

  process target;
  event never;
  int went_on;

  function automatic void expect_state(process::state got, process::state want, string what);
    if (got !== want) $fatal(1, "%s was %0d, expected %0d", what, got, want);
  endfunction

  function automatic void expect_text(string got, string want, string what);
    if (got != want) $fatal(1, "%s was '%s', expected '%s'", what, got, want);
  endfunction

  initial begin
    process::state local_state;
    automatic Holder holder = new;
    process ended;

    expect_state(unset, process::FINISHED, "a variable never written");

    seen = process::self().status();
    if (seen !== process::RUNNING) $fatal(1, "the calling process reads %0d", seen);
    if (seen !== 1) $fatal(1, "RUNNING was %0d, expected 1", seen);
    expect_text($sformatf("%0d", seen), "1", "RUNNING as a decimal");

    fork
      begin
        target = process::self();
        @never;
        went_on = 1;
      end
      ended = process::self();
    join_none
    #1;

    seen = ended.status();
    if (seen !== process::FINISHED) $fatal(1, "an ended process reads %0d", seen);
    seen = target.status();
    if (seen !== process::WAITING) $fatal(1, "a waiting process reads %0d", seen);
    target.suspend();
    seen = target.status();
    if (seen !== process::SUSPENDED) $fatal(1, "a suspended process reads %0d", seen);
    target.kill();
    seen = target.status();
    if (seen !== process::KILLED) $fatal(1, "a killed process reads %0d", seen);

    local_state = target.status();
    elements[1] = target.status();
    aliased = target.status();
    recorded.held = target.status();
    holder.held = target.status();
    expect_state(local_state, process::KILLED, "a local variable");
    expect_state(elements[1], process::KILLED, "an element of an array");
    expect_state(aliased, process::KILLED, "a variable of a typedef");
    expect_state(recorded.held, process::KILLED, "a member of a structure");
    expect_state(holder.held, process::KILLED, "a property of a class");
    expect_state(FromParameter, process::SUSPENDED, "a parameter");

    expect_text(seen.name(), "KILLED", "the name of KILLED");
    expect_text($sformatf("%p", seen), "KILLED", "KILLED as a pattern");
    if (seen.num() !== 5) $fatal(1, "num was %0d, expected 5", seen.num());
    expect_state(seen.first(), process::FINISHED, "the first member");
    expect_state(seen.last(), process::KILLED, "the last member");
    expect_state(seen.prev(), process::SUSPENDED, "the member before KILLED");
    expect_state(seen.next(), process::FINISHED, "the member after KILLED");

    if ($cast(seen, 9) !== 0) $fatal(1, "9 was cast to a state");
    expect_state(seen, process::KILLED, "a variable a failed cast left");
    if ($cast(seen, 2) !== 1) $fatal(1, "2 was not cast to a state");
    expect_state(seen, process::WAITING, "a variable cast from 2");

    if (went_on !== 0) $fatal(1, "a killed process went on");
    $display("All checks passed");
  end
endmodule
