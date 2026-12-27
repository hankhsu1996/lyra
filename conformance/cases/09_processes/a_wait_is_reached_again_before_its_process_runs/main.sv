// A process waiting on several things may have one of them change, and another
// change after it, before it runs. The run that follows reads both changes
// (LRM 4.3, 4.5), and the wait after it is begun afresh, so a later change of
// any of them is an event again (LRM 9.4.2). It holds of a wait whose process
// keeps a value to compare with, an expression of two variables, and of one
// that keeps none, a list, an implicit list (LRM 9.2.2.2.1), a continuous
// assignment (LRM 10.3.2) and parts of one variable. A tool may let a process
// run between the two changes too (LRM 4.7), so each check is on what a
// process left and on whether a change made on its own runs it once more.
//
// A continuous assignment evaluates whenever its operands change, one that its
// own evaluation makes included (LRM 4.9.1, 10.3.2), a part of a variable as
// much as a whole one.
module Top;
  logic [3:0] a = 0, b = 0;
  logic [95:0] v = '0;

  logic [3:0] sum_at_change = 0;
  int sum_changes = 0;
  always @(a + b) begin
    sum_at_change = a + b;
    sum_changes++;
  end

  logic [3:0] listed = 0;
  int list_changes = 0;
  always @(a or b) begin
    listed = a ^ b;
    list_changes++;
  end

  logic [3:0] implied;
  always_comb implied = a ^ b;

  wire [3:0] assigned;
  assign assigned = a ^ b;

  logic [1:0] parts;
  always_comb parts = {v[70], v[3]};

  // Steps the low byte of `steps` on until it reaches `last`, a step an
  // evaluation.
  logic [15:0] steps = '0;
  logic [7:0] last = 0;
  function automatic logic step(logic [7:0] now, logic [7:0] until_);
    if (now < until_) steps[7:0] = now + 1;
    return now >= until_;
  endfunction
  wire stepped = step(steps[7:0], last);

  int so_far;

  initial begin
    #1;
    a = 1;
    b = 2;
    v[3] = 1;
    v[70] = 1;
    #1;
    if (sum_at_change !== 4'd3)
      $fatal(1, "the wait on a sum left %0d, expected 3", sum_at_change);
    if (listed !== 4'd3) $fatal(1, "the list left %0d, expected 3", listed);
    if (implied !== 4'd3) $fatal(1, "always_comb left %0d, expected 3", implied);
    if (assigned !== 4'd3) $fatal(1, "assign left %0d, expected 3", assigned);
    if (parts !== 2'b11) $fatal(1, "the parts left %b, expected 11", parts);

    // The sum moves back to what it was while the process may still wait to
    // run, and then changes by itself.
    a = 2;
    b = 1;
    #1 so_far = sum_changes;
    a = 3;
    #1;
    if (sum_changes != so_far + 1 || sum_at_change !== 4'd4)
      $fatal(1,
             "the wait on a sum ran %0d times and left %0d, expected once and 4",
             sum_changes - so_far, sum_at_change);

    so_far = list_changes;
    b = 4;
    #1;
    if (list_changes != so_far + 1 || listed !== 4'd7)
      $fatal(1, "the list ran %0d times and left %0d, expected once and 7",
             list_changes - so_far, listed);
    if (implied !== 4'd7) $fatal(1, "always_comb left %0d, expected 7", implied);
    if (assigned !== 4'd7) $fatal(1, "assign left %0d, expected 7", assigned);

    v[70] = 0;
    v[3] = 0;
    v[70] = 1;
    #1;
    if (parts !== 2'b10) $fatal(1, "the parts left %b, expected 10", parts);

    last = 5;
    #1;
    if (steps !== 16'd5 || stepped !== 1'b1)
      $fatal(1, "an assignment changing part of what it reads left %0d and %b, expected 5 and 1",
             steps, stepped);
    $display("All checks passed");
  end
endmodule
