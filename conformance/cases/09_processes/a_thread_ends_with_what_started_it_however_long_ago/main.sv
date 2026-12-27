// `disable fork` ends the descendants of subprocesses that have already
// terminated (LRM 9.6.3), and kill() on a process that has finished ends the
// descendants still running and leaves its own status alone (LRM 9.7), so a
// thread several generations down is reached though every process between has
// ended, whether or not a handle still names one of them. What is reached is
// what descends from the process named, so a thread beside it goes on. A
// disable of a task ends every activity enabled within it, whichever thread
// enabled it and however long ago that thread ended (LRM 9.6.2): among tasks
// starting each other in threads, a disable of one ends what the others went
// on to start, and one of those threads may be what makes the disable.
module Top;
  // Starts a thread that starts the next and ends, `links` times over; the last
  // one adds one to `reached` at time 50.
  int reached[6];
  process link_of[6][4];

  function automatic void start(int chain, int link);
    fork
      begin
        link_of[chain][link] = process::self();
        #1;
        if (link < 3) start(chain, link + 1);
        else #46 reached[chain] = reached[chain] + 1;
      end
    join_none
  endfunction

  initial begin : by_disable_fork
    start(0, 0);
    #10 disable fork;
    #90;
  end

  // Every handle to a link that ended is dropped first.
  initial begin : by_disable_fork_with_no_handle
    start(1, 0);
    #10;
    foreach (link_of[1][i]) link_of[1][i] = null;
    disable fork;
    #90;
  end

  int first_finished = 0;
  initial begin : by_kill_of_the_first
    start(2, 0);
    #10 link_of[2][0].kill();
    if (link_of[2][0].status() == process::FINISHED) first_finished = 1;
    #90;
  end

  // Only the handle to a middle link is left, and what the first one started
  // beside it is not its descendant.
  int beside = 0;
  initial begin : by_kill_of_a_middle_link
    fork
      begin
        fork
          #50 beside = 1;
        join_none
        start(3, 0);
      end
    join_none
    #10;
    link_of[3][0] = null;
    link_of[3][2] = null;
    link_of[3][3] = null;
    link_of[3][1].kill();
    #90;
  end

  // The handles go only once the threads they named were ended.
  int ended_twice = 0;
  initial begin : ended_again
    start(4, 0);
    #10 link_of[4][1].kill();
    link_of[4][0].kill();
    disable fork;
    if (link_of[4][3].status() == process::KILLED) ended_twice = 1;
    foreach (link_of[4][i]) link_of[4][i] = null;
    disable fork;
    #90;
  end

  initial start(5, 0);

  int ping_ran = 0;
  int pong_ran = 0;
  task automatic ping(int left);
    fork
      begin
        #1;
        if (left > 0) pong(left - 1);
        #40 ping_ran = ping_ran + 1;
      end
    join_none
  endtask
  task automatic pong(int left);
    fork
      begin
        #1;
        if (left > 0) ping(left - 1);
        #40 pong_ran = pong_ran + 1;
      end
    join_none
  endtask

  // The first thread was started by `ping` alone, so a disable of `pong` leaves
  // it; every later one was started within both.
  initial ping(5);
  initial #20 disable pong;

  int looped = 0;
  int went_on = 0;
  task automatic loop(int left);
    fork
      begin
        #1 looped = looped + 1;
        loop(left - 1);
        if (left == 0) disable loop;
        #40 went_on = went_on + 1;
      end
    join_none
  endtask
  initial loop(5);

  int finished_at = 0;
  initial #100 finished_at = $time;

  final begin
    if (finished_at !== 100) $fatal(1, "the run ended before time 100");
    if (reached[0] !== 0)
      $fatal(1, "a thread went on past a disable fork above it");
    if (reached[1] !== 0)
      $fatal(1, "a thread no handle leads to went on past a disable fork");
    if (reached[2] !== 0)
      $fatal(1, "a thread went on past a kill of the first link");
    if (first_finished !== 1)
      $fatal(1, "a finished process is not FINISHED once it was killed");
    if (reached[3] !== 0)
      $fatal(1, "a thread went on past a kill of a middle link");
    if (beside !== 1)
      $fatal(1, "a kill ended a thread beside the process it named");
    if (reached[4] !== 0) $fatal(1, "a thread went on past the first kill");
    if (ended_twice !== 1) $fatal(1, "the last link was not killed");
    if (reached[5] !== 1) $fatal(1, "a chain nothing ended did not finish");
    if (ping_ran !== 1 || pong_ran !== 0)
      $fatal(1, "%0d threads of ping and %0d of pong went on, expected 1 and 0",
             ping_ran, pong_ran);
    if (looped !== 6 || went_on !== 0)
      $fatal(1, "%0d threads looped and %0d went on, expected 6 and 0", looped,
             went_on);
    $display("All checks passed");
  end
endmodule
