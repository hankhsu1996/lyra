// A step of a for-loop may be a call of $finish (LRM 12.7.1, A.6.8), which ends
// the simulation after the first pass (LRM 20.2). The step written after it and
// the pass after that never run, and neither does what follows the loop, while a
// final procedure still executes (LRM 9.2.3).
module Top;
  int passes;
  int later_steps;
  int after_loop;

  initial begin
    for (int i = 0; i < 3; $finish, later_steps++) passes++;
    after_loop++;
  end

  final begin
    if (passes !== 1) $fatal(1, "passes was %0d, expected 1", passes);
    if (later_steps !== 0) $fatal(1, "later_steps was %0d, expected 0", later_steps);
    if (after_loop !== 0) $fatal(1, "after_loop was %0d, expected 0", after_loop);
    $display("All checks passed");
  end
endmodule
