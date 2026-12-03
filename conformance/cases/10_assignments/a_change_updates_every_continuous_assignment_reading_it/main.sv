// A continuous assignment updates its target whenever an operand changes
// (LRM 10.3.2), whatever else waits on that operand: assignments written
// before and after a procedure waiting on the same vector each take its new
// value, and the procedure wakes once.
module Top;
  logic [7:0] x = 0;
  logic [7:0] before_it, after_it;
  int woken;

  assign before_it = x;
  always @(x) if ($time > 0) woken++;
  assign after_it = x;

  initial begin
    #1 x = 5;
    #1;
    if (before_it !== 5) $fatal(1, "before_it was %0d, expected 5", before_it);
    if (after_it !== 5) $fatal(1, "after_it was %0d, expected 5", after_it);
    if (woken !== 1)
      $fatal(1, "the procedure woke %0d times, expected 1", woken);
    $display("All checks passed");
  end
endmodule
