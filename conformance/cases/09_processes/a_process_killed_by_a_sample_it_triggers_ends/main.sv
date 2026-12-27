// A covergroup sampled on an event is sampled as the event occurs (LRM 19.3), so
// a function its coverpoint calls runs inside the statement that made the event
// occur. Killing the process executing that statement ends it before the kill
// returns (LRM 9.7): it is KILLED, no statement of it after that one runs, and
// what it started ends with it. That holds whether its body waits at its head,
// waits in a loop, is a thread, triggers from a task it calls, writes a variable
// rather than triggering, or has nothing left to run, and whether the kill names
// it or the process that started it, comes from a sample of a sample, or comes
// from the covergroup's event as it is first waited for. Every other covergroup
// sampled on the event is sampled still.
module Top;
  localparam int kHead = 0;
  localparam int kLoop = 1;
  localparam int kThread = 2;
  localparam int kInATask = 3;
  localparam int kWrite = 4;
  localparam int kStarter = 5;
  localparam int kNested = 6;
  localparam int kLastStatement = 7;
  localparam int kMakingIt = 8;
  localparam int kPositions = 9;

  process victim[kPositions];
  int runs[kPositions];
  int went_on[kPositions];
  int branch_ran = 0;
  int sampled_beside = 0;

  function automatic int end_it(int which);
    if (victim[which] != null) victim[which].kill();
    return 0;
  endfunction

  function automatic int count_it();
    sampled_beside = sampled_beside + 1;
    return 0;
  endfunction

  event occurs[kPositions];
  covergroup killing(int which) @(occurs[which]);
    coverpoint end_it(which);
  endgroup
  killing head = new(kHead);
  killing loop = new(kLoop);
  killing thread = new(kThread);
  killing in_a_task = new(kInATask);
  killing starter = new(kStarter);
  killing last = new(kLastStatement);

  covergroup beside @(occurs[kThread]);
    coverpoint count_it();
  endgroup
  beside also_sampled = new;

  bit a = 0;
  bit never = 0;

  always @(a) begin
    victim[kHead] = process::self();
    runs[kHead] = runs[kHead] + 1;
    ->occurs[kHead];
    went_on[kHead] = 1;
  end

  always begin
    @(a);
    victim[kLoop] = process::self();
    runs[kLoop] = runs[kLoop] + 1;
    ->occurs[kLoop];
    went_on[kLoop] = 1;
    if (never) #1;
  end

  initial begin
    fork
      begin
        victim[kThread] = process::self();
        fork
          #10 branch_ran = 1;
        join_none
        #1->occurs[kThread];
        went_on[kThread] = 1;
        fork
          #5 branch_ran = 1;
        join_none
      end
    join_none
  end

  task automatic triggers(int which);
    ->occurs[which];
    went_on[which] = 1;
  endtask
  initial begin
    victim[kInATask] = process::self();
    #1 triggers(kInATask);
    went_on[kInATask] = 1;
  end

  bit written = 0;
  covergroup by_write @(posedge written);
    coverpoint end_it(kWrite);
  endgroup
  by_write on_write = new;
  initial begin
    victim[kWrite] = process::self();
    #1 written = 1;
    went_on[kWrite] = 1;
  end

  initial begin
    victim[kStarter] = process::self();
    fork
      begin
        #1->occurs[kStarter];
        went_on[kStarter] = 1;
      end
    join
    went_on[kStarter] = 1;
  end

  event outer;
  event inner;
  function automatic int trigger_inner();
    ->inner;
    return 0;
  endfunction
  covergroup by_outer @(outer);
    coverpoint trigger_inner();
  endgroup
  covergroup by_inner @(inner);
    coverpoint end_it(kNested);
  endgroup
  by_outer on_outer = new;
  by_inner on_inner = new;
  initial begin
    victim[kNested] = process::self();
    #1->outer;
    went_on[kNested] = 1;
  end

  function automatic bit end_and_answer();
    void'(end_it(kMakingIt));
    return 0;
  endfunction
  covergroup by_its_event @(posedge end_and_answer());
    coverpoint a;
  endgroup
  by_its_event made;
  initial begin
    victim[kMakingIt] = process::self();
    #1 made = new;
    went_on[kMakingIt] = 1;
  end

  initial begin
    victim[kLastStatement] = process::self();
    #1->occurs[kLastStatement];
  end

  initial begin
    #1 a = 1;
    #1 a = 0;
    #1 a = 1;
    #20;
    if (runs[kHead] !== 1)
      $fatal(1, "waiting at its head it ran %0d", runs[kHead]);
    if (runs[kLoop] !== 1)
      $fatal(1, "waiting in a loop it ran %0d", runs[kLoop]);
    if (branch_ran !== 0) $fatal(1, "what the thread started went on");
    if (sampled_beside !== 1)
      $fatal(1, "the covergroup beside was sampled %0d", sampled_beside);
    foreach (victim[i]) begin
      if (victim[i].status() != process::KILLED)
        $fatal(1, "process %0d is %0d, not KILLED", i, victim[i].status());
      if (went_on[i] !== 0) $fatal(1, "process %0d went on past its kill", i);
    end
    $display("All checks passed");
  end
endmodule
