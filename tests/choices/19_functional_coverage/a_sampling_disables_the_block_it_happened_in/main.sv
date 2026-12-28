// What a disable statement within a function does to a block that called the
// function is undefined (LRM 9.6.2). A covergroup is sampled the instant its
// event occurs, as though the process triggering the event called `sample()`
// (LRM 19.3), so a function a coverpoint calls (LRM 19.5) is called from every
// block that process is inside. Lyra carries such a disable out as one a task
// makes: the process goes on with the statement after the block and runs
// nothing more inside it -- whether it triggered a named event, changed the
// variable of an event control, ended a task whose end is the event, or ended
// the disabled block itself, and whether or not the procedure ever waits inside
// the block. This case holds Lyra to that.
module Top;
  event by_name;
  event by_always;
  logic by_value = 0;
  logic start = 0;

  int named_inside = 0, named_after = 0;
  int value_inside = 0, value_after = 0;
  int always_inside = 0, always_after = 0;
  int ended_inside = 0, ended_after = 0;
  int own_samples = 0, own_after = 0;
  logic again = 0;

  function automatic int leave_named();
    disable Top.on_named;
    return 1;
  endfunction
  function automatic int leave_value();
    disable Top.on_value;
    return 1;
  endfunction
  function automatic int leave_always();
    disable Top.on_always;
    return 1;
  endfunction
  function automatic int leave_ended();
    disable Top.around_end;
    return 1;
  endfunction
  function automatic int leave_own();
    own_samples++;
    disable Top.on_own;
    return 1;
  endfunction

  covergroup g_named @(by_name);
    coverpoint leave_named();
  endgroup
  covergroup g_value @(posedge by_value);
    coverpoint leave_value();
  endgroup
  covergroup g_always @(by_always);
    coverpoint leave_always();
  endgroup
  covergroup g_ended @@(end finish);
    coverpoint leave_ended();
  endgroup
  covergroup g_own @@(end on_own);
    coverpoint leave_own();
  endgroup

  g_named c_named = new;
  g_value c_value = new;
  g_always c_always = new;
  g_ended c_ended = new;
  g_own c_own = new;

  int finished = 0;
  task automatic finish();
    finished++;
  endtask

  initial begin
    #1;
    begin : on_named
      ->by_name;
      named_inside++;
    end
    named_after++;
    begin : on_value
      by_value = 1;
      value_inside++;
    end
    value_after++;
    begin : around_end
      finish();
      ended_inside++;
    end
    ended_after++;
    start = 1;
    repeat (6) #1 again = ~again;
  end

  int own_inside = 0;
  always @(posedge again) begin
    begin : on_own
      own_inside++;
    end
    own_after++;
  end

  always @(posedge start) begin
    begin : on_always
      ->by_always;
      always_inside++;
    end
    always_after++;
  end

  final begin
    if (named_inside !== 0)
      $fatal(1, "named_inside was %0d, expected 0", named_inside);
    if (named_after !== 1)
      $fatal(1, "named_after was %0d, expected 1", named_after);
    if (value_inside !== 0)
      $fatal(1, "value_inside was %0d, expected 0", value_inside);
    if (value_after !== 1)
      $fatal(1, "value_after was %0d, expected 1", value_after);
    if (always_inside !== 0)
      $fatal(1, "always_inside was %0d, expected 0", always_inside);
    if (always_after !== 1)
      $fatal(1, "always_after was %0d, expected 1", always_after);
    if (finished !== 1) $fatal(1, "finished was %0d, expected 1", finished);
    if (ended_inside !== 0)
      $fatal(1, "ended_inside was %0d, expected 0", ended_inside);
    if (ended_after !== 1)
      $fatal(1, "ended_after was %0d, expected 1", ended_after);
    if (own_inside !== 3)
      $fatal(1, "own_inside was %0d, expected 3", own_inside);
    if (own_samples !== 3)
      $fatal(1, "own_samples was %0d, expected 3", own_samples);
    if (own_after !== 3)
      $fatal(1, "own_after was %0d, expected 3", own_after);
    $display("All checks passed");
  end
endmodule
