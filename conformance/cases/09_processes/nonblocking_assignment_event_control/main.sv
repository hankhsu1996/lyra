// A nonblocking assignment carrying an event control reads its right-hand side
// where the statement is reached and leaves the update for the event, without
// suspending the procedure (LRM 9.4.5, 10.4.2). Everything the update needs is
// settled where the statement stands -- the value it writes, and the place it
// writes it, index and all -- so a later write to any of that does not reach an
// update still to come, and two updates to one variable land in the order the
// statements ran.
//
// What is not settled there is which time slot the update lands in: that is the
// slot the event happens in, and within it the update is a nonblocking update
// like any other, so a procedure the same event wakes reads the value the
// target held before it. The repeat form waits for that many occurrences of the
// event first; a count that is negative, or holds an unknown or high-impedance
// bit, leaves none to wait for, so the update is made as though the statement
// had no repeat (LRM 9.4.5). The standard makes no process of any of this, so
// `wait fork` does not wait for an update that has not happened yet.
//
// The control itself is executed where the statement stands (LRM 9.4.5): a
// change the procedure makes straight after the statement is an event for it,
// and an event the control names is the object that event names there, whatever
// it names afterwards (LRM 15.5.5.1).
module Top;
  logic clk = 0;
  event tick;
  int source = 1;

  int on_edge = 9;
  int on_event = 9;
  int after_two = 9;
  int negative = -3;
  logic [3:0] one_unknown = 4'b1x01;
  logic [3:0] one_high_impedance = 4'b10z1;
  int after_negative_count = 9;
  int after_one_unknown_count = 9;
  int after_one_high_impedance_count = 9;
  int before_first_edge[3];
  int ordered = 9;
  int mem[0:1];
  int index = 0;
  int read_before_edge = 9;
  int wait_fork_time = 9;
  int seen_at_edge = 9;
  logic armed = 0;
  int on_own_change = 9;
  event first_object, second_object, named;
  int on_object_named = 9;

  // Rising edges at 5, 15, 25 and 35.
  initial repeat (8) #5 clk = ~clk;
  initial #7 -> tick;
  initial #3 -> first_object;

  // Rewriting the operand after time zero reaches none of the updates.
  initial #1 source = 99;

  // The event that makes an update due wakes this procedure in the same slot,
  // and the update is not made until the nonblocking region of it.
  initial begin
    @(posedge clk);
    seen_at_edge = on_edge;
  end

  // The first edge is at 5, so an update made by then waited for none.
  initial begin
    #2;
    before_first_edge[0] = after_negative_count;
    before_first_edge[1] = after_one_unknown_count;
    before_first_edge[2] = after_one_high_impedance_count;
  end

  initial begin
    mem[0] = 9;
    mem[1] = 9;
    on_edge <= @(posedge clk) source;
    on_event <= @(tick) source;
    after_two <= repeat (2) @(posedge clk) source;
    after_negative_count <= repeat (negative) @(posedge clk) source;
    after_one_unknown_count <= repeat (one_unknown) @(posedge clk) source;
    after_one_high_impedance_count <=
        repeat (one_high_impedance) @(posedge clk) source;
    ordered <= @(posedge clk) 1;
    ordered <= @(posedge clk) 2;
    mem[index] <= @(posedge clk) source;
    index = 1;
    on_own_change <= @(armed) 1;
    armed = 1;
    named = first_object;
    on_object_named <= @(named) 1;
    named = second_object;
    // Nothing above blocked, so the procedure is still at time zero and no
    // update has been made -- and `wait fork` has nothing to wait for.
    read_before_edge = on_edge;
    wait fork;
    wait_fork_time = $time;
  end

  final begin
    if (read_before_edge !== 9)
      $fatal(
          1, "the procedure read %0d without blocking, expected the un-updated 9",
          read_before_edge);
    if (wait_fork_time !== 0)
      $fatal(
          1, "`wait fork` returned at time %0d, expected 0 -- a pending update is not a process",
          wait_fork_time);
    if (seen_at_edge !== 9)
      $fatal(
          1, "a procedure woken by the same edge read %0d, expected the un-updated 9",
          seen_at_edge);
    if (on_edge !== 1)
      $fatal(1, "the edge-scheduled update stored %0d, expected 1", on_edge);
    if (on_event !== 1)
      $fatal(1, "the named-event-scheduled update stored %0d, expected 1", on_event);
    if (after_two !== 1)
      $fatal(1, "the two-edge-scheduled update stored %0d, expected 1", after_two);
    if (before_first_edge[0] !== 1)
      $fatal(1, "a repeat count of -3 left %0d before the first edge, expected the update 1",
             before_first_edge[0]);
    if (before_first_edge[1] !== 1)
      $fatal(1, "a repeat count with one unknown bit left %0d before the first edge, expected the update 1",
             before_first_edge[1]);
    if (before_first_edge[2] !== 1)
      $fatal(1, "a repeat count with one high-impedance bit left %0d before the first edge, expected the update 1",
             before_first_edge[2]);
    if (ordered !== 2)
      $fatal(1, "two updates to one variable left %0d, expected the later 2", ordered);
    if (mem[0] !== 1)
      $fatal(1, "element 0 holds %0d, expected the update to reach the index the statement read",
             mem[0]);
    if (on_own_change !== 1)
      $fatal(1, "a change made straight after the statement left %0d, expected the update 1",
             on_own_change);
    if (on_object_named !== 1)
      $fatal(1, "an update on an event left %0d, expected the object it named at the statement to land it",
             on_object_named);
    if (mem[1] !== 9)
      $fatal(1, "the update reached element 1, whose index was written after the statement");
    $display("All checks passed");
  end
endmodule
