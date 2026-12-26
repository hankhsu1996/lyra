// LRM 9.4.2.2 builds an @* list by adding "all nets and variables that are read
// by the statement", and states that as every identifier that appears in it
// but one that appears only as the target of an assignment. The two part on the
// target of a compound assignment and the operand of ++, which appear only as a
// target and yet are read: LRM 11.4.1 makes `x += 1` the same as `x = x + 1`,
// and LRM 11.4.2 makes ++ behave as such an assignment. Lyra lists what the
// statement reads, so another process's write of either runs it again. This
// case holds Lyra to that.
module Top;
  int go = 0;
  int by_compound, by_increment;
  int compound_runs, increment_runs;

  always @* begin
    if (go) compound_runs = compound_runs + 1;
    by_compound += 1;
  end
  always @* begin
    if (go) increment_runs = increment_runs + 1;
    by_increment++;
  end

  initial begin
    #1;
    go = 1;
    #1;
    by_compound = 9;
    by_increment = 9;
    #1;
    if (compound_runs !== 2)
      $fatal(1, "a compound assignment's target ran the statement %0d times, expected 2",
             compound_runs);
    if (by_compound !== 10) $fatal(1, "by_compound was %0d, expected 10", by_compound);
    if (increment_runs !== 2)
      $fatal(1, "the operand of ++ ran the statement %0d times, expected 2", increment_runs);
    if (by_increment !== 10) $fatal(1, "by_increment was %0d, expected 10", by_increment);
    $display("All checks passed");
  end
endmodule
