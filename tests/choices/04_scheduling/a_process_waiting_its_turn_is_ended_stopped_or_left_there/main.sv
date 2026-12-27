// Lyra runs a process that one change reaches along two ways after every
// process writing what it reads, so such a process waits its turn while others
// run, an order the standard leaves open (LRM 4.7). What becomes of it
// meanwhile is what becomes of any process about to run: killed, it runs no
// more; suspended, it keeps its place in the order once it is resumed (LRM
// 9.7); and where the process running ahead of it ends itself part way
// through, it runs as it would have.
//
// A continuous assignment of a program belongs to the reactive set (LRM
// 24.3.1), so one that a change made by the design reaches along two ways
// waits there, and runs once the active set is empty (LRM 4.5).
//
// Each reader here reads `a` and what a writer computes from it, and counts
// its runs through a function, so the count is no part of what it waits for
// (LRM 9.4.2.2).
program reads_the_design (
    input logic a,
    output wire [1:0] seen
);
  wire inverted;
  assign seen = {inverted, a};
  assign inverted = ~a;
endprogram

module Top;
  logic a = 0;

  int killed_runs = 0, stopped_runs = 0, left_runs = 0;
  function automatic void killed_ran();
    killed_runs++;
  endfunction
  function automatic void stopped_ran();
    stopped_runs++;
  endfunction
  function automatic void left_ran();
    left_runs++;
  endfunction

  process killed, stopped;
  logic killed_from, killed_value;
  always @* begin
    killed = process::self();
    killed_value = killed_from ^ a;
    killed_ran();
  end
  assign killed_from = ~a;

  logic stopped_from;
  logic [1:0] stopped_value;
  always @* begin
    stopped = process::self();
    stopped_value = {stopped_from, a};
    stopped_ran();
  end
  assign stopped_from = ~a;

  logic left_from, reached_end = 0;
  logic [1:0] left_value;
  function automatic void end_itself(logic now);
    process self = process::self();
    if (now) self.kill();
  endfunction
  always @* begin
    left_value = {left_from, a};
    left_ran();
  end
  always @(a) begin
    end_itself(a);
    reached_end = 1;
  end
  assign left_from = ~a;

  wire [1:0] seen;
  logic [1:0] seen_in_the_active_set;
  reads_the_design reads (.a(a), .seen(seen));

  initial begin
    #1 {killed_runs, stopped_runs, left_runs} = '0;
    a = 1;
    killed.kill();
    stopped.suspend();
    stopped.resume();
    #0 seen_in_the_active_set = seen;
    #1;
    if (killed_runs != 0 || killed_value !== 1'b1)
      $fatal(1, "the killed reader ran %0d times and holds %b, expected 0 and 1",
             killed_runs, killed_value);
    if (stopped_runs != 1 || stopped_value !== 2'b01)
      $fatal(1,
             "the reader stopped and resumed ran %0d times and holds %b, expected 1 and 01",
             stopped_runs, stopped_value);
    if (reached_end !== 1'b0)
      $fatal(1, "the process that ended itself ran on");
    if (left_runs != 1 || left_value !== 2'b01)
      $fatal(1,
             "the reader after a process that ended itself ran %0d times and holds %b, expected 1 and 01",
             left_runs, left_value);
    if (seen_in_the_active_set !== 2'b10)
      $fatal(1, "the program computed %b in the active set, expected 10 still",
             seen_in_the_active_set);
    if (seen !== 2'b01)
      $fatal(1, "the program computed %b, expected 01", seen);
    $display("All checks passed");
  end
endmodule
