// An attempt still in flight as the run ends comes to what the trace up to then
// says (Annex F.5.3.1), and its statement runs then. An abort condition is
// evaluated in the last time step as in any (LRM 16.12.14), and like any
// expression of an assertion it may call a function, one that disables a block
// of its own among them (LRM 9.6.2). The statement may be any an action block
// may hold: one calling such a function, one drawing a random value, and one
// ending the run (LRM 20.2), after which the design's final procedures run
// still (LRM 9.2.3).
module Top;
  logic clk = 0;
  logic stop = 0;
  logic done = 0;

  function automatic bit holds(logic v);
    begin : body
      if (v) disable body;
      return 0;
    end
    return 1;
  endfunction

  function automatic int counted(int n);
    begin : body
      if (n > 0) disable body;
      return 100;
    end
    return n + 1;
  endfunction

  int kept = 0, not_kept = 0;
  a_kept: assert property (@(posedge clk)
      accept_on (holds(stop)) (1 ##[1:20] done))
    kept = counted(1);
  else not_kept++;

  int strong_held = 0, strong_failed = 0;
  a_strong: assert property (@(posedge clk)
      reject_on (holds(stop)) s_eventually done)
    strong_held++;
  else strong_failed = counted(2);

  int drawn = -1;
  a_draws: assert property (@(posedge clk) 1 ##[1:20] done)
    drawn = $urandom_range(7, 5);

  int ended = 0;
  a_ends: assert property (@(posedge clk) 1 ##[1:20] done) begin
    ended++;
    $finish;
    ended++;
  end

  // The tick is at 5 and the run ends in a later time step than any tick.
  initial begin
    #5 clk = 1;
    #29 $finish;
  end

  final begin
    if (kept !== 2) $fatal(1, "kept was %0d, expected 2", kept);
    if (not_kept !== 0) $fatal(1, "not_kept was %0d, expected 0", not_kept);
    if (strong_held !== 0)
      $fatal(1, "strong_held was %0d, expected 0", strong_held);
    if (strong_failed !== 3)
      $fatal(1, "strong_failed was %0d, expected 3", strong_failed);
    if (!(drawn inside {[5:7]}))
      $fatal(1, "drawn was %0d, expected a value from 5 to 7", drawn);
    if (ended !== 1) $fatal(1, "ended was %0d, expected 1", ended);
    $display("All checks passed");
  end
endmodule
