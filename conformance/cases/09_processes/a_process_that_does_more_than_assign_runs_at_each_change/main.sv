// A process runs at each change of what it waits for, and does then whatever
// its text does beside giving its target a value: a function it calls counts
// its calls in a static variable (LRM 13.4.2), reads a variable the caller's
// text never names, which triggers a continuous assignment no more than the
// function's own text does (LRM 10.3.2), asks the time (LRM 20.3.1), or triggers
// an event (LRM 15.5.1). A procedure a process handle suspended does not run,
// and once resumed goes on from its wait (LRM 9.7).
module Cells #(int COUNT = 1, int LATE = 0);
  logic gate = 1'b0;
  logic [3:0] hidden = 4'd0;
  logic [3:0] a = 4'd0;
  int calls = 0;
  int triggers = 0;
  event ran;

  function logic [3:0] Counted(logic by);
    calls++;
    return 4'd3;
  endfunction
  function automatic logic [3:0] Hidden(logic by);
    return hidden;
  endfunction

  logic [3:0] counted[COUNT], read[COUNT], quiet[COUNT], stopped[COUNT];
  logic late[COUNT];
  process handle[COUNT];

  for (genvar i = 0; i < COUNT; i++) begin : cell_of
    assign late[i] = gate && $time >= LATE;
    assign counted[i] = Counted(gate);
    assign read[i] = Hidden(gate);
    always @(gate) begin
      quiet[i] = 4'd6;
      if (i == 0) ->ran;
    end
    always begin
      handle[i] = process::self();
      forever @(gate or a) stopped[i] = a;
    end
  end
  always @(ran) triggers++;

  // What another process, waiting on each target, makes of it.
  logic [3:0] shown_counted[COUNT], shown_read[COUNT], shown_quiet[COUNT];
  logic [3:0] shown_stopped[COUNT];
  logic shown_late[COUNT];
  for (genvar i = 0; i < COUNT; i++) begin : reader_of
    assign shown_counted[i] = counted[i];
    assign shown_read[i] = read[i];
    assign shown_quiet[i] = quiet[i];
    assign shown_stopped[i] = stopped[i];
    assign shown_late[i] = late[i];
  end

  task automatic Toggle();
    automatic int calls_before = calls;
    automatic int triggers_before = triggers;
    automatic logic late_now;
    gate = !gate;
    late_now = gate && $time >= LATE;
    #1;
    for (int i = 0; i < COUNT; i++) begin
      if (shown_late[i] !== late_now)
        $fatal(1, "late[%0d] was %b, expected %b", i, shown_late[i], late_now);
      if (shown_counted[i] !== 4'd3 || shown_quiet[i] !== 4'd6)
        $fatal(1, "counted[%0d] was %0d and quiet %0d, expected 3 and 6", i,
               shown_counted[i], shown_quiet[i]);
    end
    if (calls - calls_before < COUNT)
      $fatal(1, "a change made %0d calls of %0d", calls - calls_before, COUNT);
    if (triggers == triggers_before) $fatal(1, "a change triggered no event");
  endtask

  task automatic Run();
    #1;
    repeat (12) Toggle();
    hidden = 4'd11;
    #1;
    Toggle();
    foreach (read[i])
      if (shown_read[i] !== 4'd11)
        $fatal(1, "read[%0d] was %0d, expected 11", i, shown_read[i]);
    foreach (handle[i]) handle[i].suspend();
    a = 4'd8;
    #1;
    Toggle();
    foreach (stopped[i])
      if (stopped[i] !== 4'd0)
        $fatal(1, "stopped[%0d] was %0d while suspended", i, stopped[i]);
    foreach (handle[i]) handle[i].resume();
    #1;
    Toggle();
    foreach (stopped[i])
      if (stopped[i] !== 4'd8)
        $fatal(1, "stopped[%0d] was %0d, expected 8", i, stopped[i]);
    repeat (12) Toggle();
    foreach (handle[i]) handle[i].kill();
    a = 4'd2;
    #1;
    Toggle();
    foreach (stopped[i])
      if (stopped[i] !== 4'd8)
        $fatal(1, "stopped[%0d] was %0d once killed", i, stopped[i]);
  endtask
endmodule

// What each target is given rests on something no change of which runs its
// process: a variable a function reads, one the list leaves out, or the time.
// While that holds the answer at 0 a change of `moves` makes no difference, and
// once it does not, the next change has to show.
module Beyond #(int LATE = 0);
  logic moves = 1'b0, stays = 1'b1;
  logic hidden = 1'b0;

  function automatic logic Hidden(logic by);
    return by & hidden;
  endfunction

  logic by_call, by_called, by_list, by_time, by_timed;
  assign by_call = moves & Hidden(stays);
  always @(moves or stays) by_called = moves & Hidden(stays);
  always @(moves or stays) by_list = moves & (stays & hidden);
  assign by_time = moves & (stays & ($time >= LATE));
  always @(moves or stays) by_timed = moves & (stays & ($time >= LATE));

  task automatic Check(logic expected);
    if ({by_call, by_called, by_list, by_time, by_timed} !== {5{expected}})
      $fatal(1, "beyond the list: %b, expected each to be %b",
             {by_call, by_called, by_list, by_time, by_timed}, expected);
  endtask

  task automatic Run();
    #1;
    repeat (24) begin
      moves = !moves;
      #1 Check(1'b0);
    end
    hidden = 1'b1;
    #(LATE - $time);
    moves = 1'b1;
    #1 Check(1'b1);
    moves = 1'b0;
    #1 Check(1'b0);
  endtask
endmodule

module Top;
  // Each becomes late in the course of the changes it is run through.
  Cells #(.COUNT(1), .LATE(10)) one ();
  Cells #(.COUNT(3), .LATE(110)) few ();
  Cells #(.COUNT(40), .LATE(210)) many ();
  Beyond #(.LATE(400)) beyond ();

  initial begin
    one.Run();
    #(100 - $time);
    few.Run();
    #(200 - $time);
    many.Run();
    #(300 - $time);
    beyond.Run();
    $display("All checks passed");
  end
endmodule
