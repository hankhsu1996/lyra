// Several nonblocking assignments to one variable are all applied at the end
// of the time step, in the order in which the statements executed, so the one
// executed last is the one whose value the variable keeps (LRM 4.6, 10.4.2).
// What the order follows is execution, not the text: one statement reached
// several times schedules one update per execution and they land in that same
// sequence. Each update is an update event of its own (LRM 4.3), so a variable
// set to 0 and then back to the 1 it held has changed twice, and a process
// waiting on it is woken though the step ends with the value it started with.
// Bits that several updates write hold what the last of them wrote, and a
// member assigned through a handle is of the object the handle named as the
// statement executed, whatever it names by the time the update lands.
module Top;
  class Counter;
    int v;
  endclass

  int written;
  int written_before_step_end;

  int looped;
  int looped_before_step_end;

  bit pulsed = 1'b1;
  bit woken_by_pulse = 1'b0;

  logic [15:0] overlapped = 16'hffff;
  Counter first, second, counter;

  initial begin
    overlapped[7:0] <= 8'h00;
    overlapped[11:4] <= 8'h5a;
    overlapped[5:4] <= 2'b11;
  end

  initial begin
    first = new;
    second = new;
    counter = first;
    counter.v <= 7;
    counter = second;
  end

  initial begin
    @(pulsed) woken_by_pulse = 1'b1;
  end

  initial begin
    pulsed <= 1'b0;
    pulsed <= 1'b1;
  end

  initial begin
    written <= 1;
    written <= 2;
    written <= 3;
    written_before_step_end = written;

    for (int i = 0; i < 4; i++) looped <= i * 10;
    looped_before_step_end = looped;

    #1;
  end

  final begin
    if (written_before_step_end !== 0)
      $fatal(1, "written_before_step_end was %0d, expected 0",
             written_before_step_end);
    if (written !== 3) $fatal(1, "written was %0d, expected 3", written);
    if (looped_before_step_end !== 0)
      $fatal(1, "looped_before_step_end was %0d, expected 0",
             looped_before_step_end);
    if (looped !== 30) $fatal(1, "looped was %0d, expected 30", looped);
    if (pulsed !== 1'b1) $fatal(1, "pulsed was %b, expected 1", pulsed);
    if (woken_by_pulse !== 1'b1)
      $fatal(1, "a wait on pulsed was not woken by its two updates");
    if (overlapped !== 16'hf5b0)
      $fatal(1, "overlapped was %h, expected f5b0", overlapped);
    if (first.v !== 7) $fatal(1, "first.v was %0d, expected 7", first.v);
    if (second.v !== 0) $fatal(1, "second.v was %0d, expected 0", second.v);
    $display("All checks passed");
  end
endmodule
