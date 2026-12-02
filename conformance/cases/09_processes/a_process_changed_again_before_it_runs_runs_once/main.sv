// A process woken by a change and changed again before it runs reads every
// change made meanwhile as it runs (LRM 4.3, 4.5), and its next wait measures
// from what its expression is worth where that wait begins (LRM 9.4.2), not
// from what it was worth when the first change woke it: an edge undone before
// the process ran leaves the next edge an event, and a value changed back to
// what first woke it is a change. A tool may let the process run between the
// writes as well (LRM 4.7), so the checks hold whether it runs once for them
// or once for each.
module Top;
  bit clk;
  int rises;

  always @(posedge clk) rises++;

  bit [3:0] a, b;
  int changes;
  int changes_before;

  always @(a or b) changes++;

  bit [3:0] sum_comb;

  always_comb sum_comb = a + b;

  wire [3:0] sum_assign;

  assign sum_assign = a + b;

  initial begin
    #1 clk = 1;
    clk = 0;
    #1;
    if (rises != 1) $fatal(1, "rises was %0d after one edge, expected 1", rises);
    clk = 1;
    #1;
    if (rises != 2) $fatal(1, "rises was %0d, expected 2", rises);

    a = 1;
    b = 2;
    a = 3;
    #1;
    if (changes < 1) $fatal(1, "changes was %0d, expected at least 1", changes);
    if (sum_comb !== 4'd5) $fatal(1, "sum_comb was %0d, expected 5", sum_comb);
    if (sum_assign !== 4'd5) $fatal(1, "sum_assign was %0d, expected 5", sum_assign);
    changes_before = changes;
    a = 1;
    #1;
    if (changes != changes_before + 1)
      $fatal(1, "changes went from %0d to %0d, expected one more", changes_before, changes);
    if (sum_comb !== 4'd3) $fatal(1, "sum_comb was %0d, expected 3", sum_comb);
    if (sum_assign !== 4'd3) $fatal(1, "sum_assign was %0d, expected 3", sum_assign);
    $display("All checks passed");
  end
endmodule
