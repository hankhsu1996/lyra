// A blocking assignment carrying an intra-assignment delay reads its right-hand
// side where the statement is reached, then suspends the procedure until the
// delay elapses and only then makes the assignment (LRM 9.4.5, Table 9-3). That
// order is what makes the data swap of LRM 9.4.5 work: both right-hand sides
// are read before either delay elapses. A stream target takes the value the same
// way, under a delay or an event control alike.
module Top;
  int source = 1;
  int target = 9;
  int completed_at = 9;
  int swapped_a = 9;
  int swapped_b = 9;

  initial begin
    target       = #10 source;
    completed_at = $time;
  end

  // Rewriting the operand during the delay reaches neither assignment.
  initial #5 source = 99;

  initial begin
    swapped_a = 3;
    swapped_b = 4;
    fork
      swapped_a = #5 swapped_b;
      swapped_b = #5 swapped_a;
    join
  end

  // A stream target is written once the control has passed, and what it
  // requires, its `with` range included, is evaluated then (LRM 10.4.1), while
  // its right-hand side was read where the statement was reached.
  int streamed_a = 0;
  int streamed_b = 0;
  int ranged[4] = '{1, 2, 3, 4};
  int range_at = 0;
  event go;

  initial {>> {streamed_a, streamed_b}} = @(go) {source, 32'd6};
  initial #7 -> go;

  initial {>> {ranged with [range_at]}} = #2 32'd9;
  initial #1 range_at = 2;

  final begin
    if (streamed_a !== 1 || streamed_b !== 6)
      $fatal(1, "the stream target took %0d and %0d, expected 1 and 6",
             streamed_a, streamed_b);
    if (ranged[0] !== 1 || ranged[2] !== 9 || ranged[3] !== 4)
      $fatal(1, "the range landed in %p, expected '{1, 2, 9, 4}", ranged);
    if (target !== 1)
      $fatal(1, "the assignment stored %0d, expected the operand read at time zero", target);
    if (completed_at !== 10)
      $fatal(1, "the assignment completed at time %0d, expected 10", completed_at);
    if (swapped_a !== 4 || swapped_b !== 3)
      $fatal(1, "the swap left a=%0d b=%0d, expected a=4 b=3", swapped_a, swapped_b);
    $display("All checks passed");
  end
endmodule
