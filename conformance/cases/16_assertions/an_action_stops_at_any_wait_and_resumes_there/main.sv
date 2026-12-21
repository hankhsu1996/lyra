// A concurrent assertion's pass or fail statement is any procedural statement
// but a concurrent assertion (LRM 16.14.1), so it may stop at any statement
// that waits and carry on from there once the wait ends: a wait statement, an
// event control and a delay (LRM 9.4), a cycle delay of the default clocking
// (LRM 14.11), a blocking assignment's intra-assignment delay (LRM 10.4.1), a
// fork-join, which waits for its branches (LRM 9.3.2), a `wait fork` for the
// processes a fork-join_none started (LRM 9.6.1), and a task enable, since a
// task may consume time (LRM 13.3) -- one that does not, and a process's
// await() (LRM 9.7), among them. A task a match item calls runs as the
// statement does, from the match it is attached to (LRM 16.11).
module Top;
  bit clk, go, ready;
  event first;
  int x, y = 5;
  process target;

  int by_wait = -1, by_event = -1, by_delay = -1, by_cycle = -1;
  int by_intra = -1, intra_value = -1, by_fork = -1, by_branch = -1;
  int past_join_none = -1, by_wait_fork = -1, by_task = -1;
  int by_waiting_task = -1, by_await = -1, by_item_task = -1;

  default clocking cb @(posedge clk);
  endclocking

  // Rising clock edges at 1, 3, 5, ...
  initial repeat (20) #1 clk = ~clk;

  task automatic no_wait();
    by_task = $time;
  endtask

  task automatic waits();
    #2 by_waiting_task = $time;
  endtask

  task automatic item_waits();
    #2 by_item_task = $time;
  endtask

  initial begin
    target = process::self();
    #6;
  end

  initial begin
    #2 go = 1;
    #2 ready = 1;
    #1 ->first;
  end

  c_wait: cover property (@(posedge go) 1) begin
    wait (ready);
    by_wait = $time;
  end

  c_event: cover property (@(posedge go) 1) begin
    @first;
    by_event = $time;
  end

  c_delay: cover property (@(posedge go) 1) begin
    #3;
    by_delay = $time;
  end

  c_cycle: cover property (@(posedge go) 1) begin
    ##2;
    by_cycle = $time;
  end

  c_intra: cover property (@(posedge go) 1) begin
    x = #2 y;
    by_intra = $time;
    intra_value = x;
  end

  c_fork: cover property (@(posedge go) 1) begin
    fork
      #1;
      #2;
    join
    by_fork = $time;
  end

  c_join_none: cover property (@(posedge go) 1) begin
    fork
      #1 by_branch = $time;
    join_none
    past_join_none = $time;
  end

  c_wait_fork: cover property (@(posedge go) 1) begin
    fork
      #2;
    join_none
    wait fork;
    by_wait_fork = $time;
  end

  c_task: cover property (@(posedge go) 1) no_wait();

  c_waiting_task: cover property (@(posedge go) 1) waits();

  c_await: cover property (@(posedge go) 1) begin
    target.await();
    by_await = $time;
  end

  c_item: cover property (@(posedge go) (1, item_waits()));

  function automatic void check(string what, int got, int expected);
    if (got !== expected)
      $fatal(1, "%s: %0d, expected %0d", what, got, expected);
  endfunction

  final begin
    check("past a wait statement", by_wait, 4);
    check("past an event control", by_event, 5);
    check("past a delay", by_delay, 5);
    check("past a cycle delay", by_cycle, 5);
    check("past an intra-assignment delay", by_intra, 4);
    check("the value an intra-assignment delay assigned", intra_value, 5);
    check("past a fork-join", by_fork, 4);
    check("in a fork-join_none's branch", by_branch, 3);
    check("past a fork-join_none", past_join_none, 2);
    check("past a wait fork", by_wait_fork, 4);
    check("in a task that does not wait", by_task, 2);
    check("in a task that waits", by_waiting_task, 4);
    check("past an await", by_await, 6);
    check("in a task a match item calls", by_item_task, 4);
    $display("All checks passed");
  end
endmodule
