// Nonblocking assignments are performed in the order the statements were
// executed (LRM 4.6), and the updates of one variable keep that order (LRM
// 10.4.2). A control inside the assignment says when its update is due (LRM
// 9.4.5), and nothing of the order: whatever each of two statements waits for,
// where both updates land in one time step the later statement's lands last.
//
// Each element of `pair` is assigned 1 and then 2 under two controls that make
// both updates due in one time step, time 5 or, for the last two elements, the
// one the statements run in, so each ends as 2 whichever came due first. The
// events happen in the order `x`, `clk`, `bits`, `y`, against the order of the
// statements waiting for them.
//
// An update not yet due when the simulation ends never lands, since no event
// still scheduled executes past the final procedures (LRM 9.2.3).
module Top;
  logic x = 0, y = 0, clk = 0;
  logic [1:0] bits = 0;
  int five = 5;
  int pair[0:16];
  int many = 0;
  int from_function = 0;
  int in_program;
  logic never = 0;
  string not_due = "what it held";
  bit checked = 0;

  event first, second;
  int triggers = 0;
  int first_was = 0, second_was = 0;
  always @(first) first_was = ++triggers;
  always @(second) second_was = ++triggers;

  // Its own assignment is executed before the one its value is for.
  function automatic int assigns_too();
    from_function <= 1;
    return 2;
  endfunction

  InProgram in_reactive (in_program);

  initial begin
    foreach (pair[i]) pair[i] = 0;
    // Two events: of two variables, of one variable by two edges, of a
    // variable and a part of it.
    pair[0] <= @(y) 1;
    pair[0] <= @(x) 2;
    pair[1] <= @(posedge clk) 1;
    pair[1] <= @(clk) 2;
    pair[2] <= @(clk) 1;
    pair[2] <= @(posedge clk) 2;
    pair[3] <= @(bits) 1;
    pair[3] <= @(bits[0]) 2;
    pair[4] <= @(bits[0]) 1;
    pair[4] <= @(bits) 2;
    pair[5] <= @(posedge y or negedge x) 1;
    pair[5] <= @(posedge x) 2;
    // An event and a delay.
    pair[6] <= @(y) 1;
    pair[6] <= #5 2;
    pair[7] <= #5 1;
    pair[7] <= @(y) 2;
    // An event and no control.
    pair[8] <= @(y) 1;
    pair[9] <= #5 1;
    // A repeated event beside each.
    pair[10] <= repeat (2) @(x) 1;
    pair[10] <= @(clk) 2;
    pair[11] <= @(y) 1;
    pair[11] <= repeat (2) @(x) 2;
    pair[12] <= repeat (2) @(x) 1;
    pair[12] <= #5 2;
    pair[13] <= #5 1;
    pair[13] <= repeat (2) @(x) 2;
    pair[14] <= repeat (2) @(x) 1;
    // A repeat of none is due where it stands.
    pair[15] <= repeat (five - 5) @(y) 1;
    pair[15] <= 2;
    pair[16] <= 1;
    pair[16] <= repeat (-1) @(y) 2;
    // An event trigger is due as an assignment is (LRM 15.5.1).
    ->> @(y) first;
    ->> @(x) second;
    // Many, coming due in turns.
    for (int i = 0; i < 100; i++) begin
      if (i % 3 == 0) many <= @(y) i;
      else if (i % 3 == 1) many <= @(x) i;
      else many <= #5 i;
    end
    many <= @(y) 100;
    // Due after the simulation ends, or never; `x` changes twice.
    not_due <= @(never) "given on an event that never happens";
    not_due <= repeat (3) @(x) "given on a third event where two happen";
    not_due <= #1000 "given long after the simulation ends";

    #5;
    pair[8] <= 2;
    pair[9] <= 2;
    pair[14] <= 2;
    x = 1;
    #0 x = 0;
    clk = 1;
    bits = 3;
    y = 1;
    #1 from_function <= assigns_too();
    #1 checked = 1;
    $finish;
  end

  final begin
    if (!checked) $fatal(1, "the statements were not all executed");
    foreach (pair[i])
      if (pair[i] !== 2)
        $fatal(1, "pair %0d ended as %0d, expected the later statement's 2",
               i, pair[i]);
    if (many !== 100)
      $fatal(1, "many ended as %0d, expected the last statement's 100", many);
    if (first_was !== 1 || second_was !== 2)
      $fatal(1, "the triggers ran as %0d and %0d, expected 1 and 2",
             first_was, second_was);
    if (from_function !== 2)
      $fatal(1, "the target ended as %0d, expected 2 from the statement executed last",
             from_function);
    if (in_program !== 2)
      $fatal(1, "a program's target ended as %0d, expected 2", in_program);
    if (not_due != "what it held")
      $fatal(1, "a target ended as \"%s\", which no update due by then gives",
             not_due);
    $display("All checks passed");
  end
endmodule

// The updates a program makes land in the Re-NBA region (LRM 24.3.1), in the
// same order.
program InProgram (output int target);
  logic x = 0, y = 0;
  initial begin
    target <= @(y) 1;
    target <= @(x) 2;
    #5 x = 1;
    y = 1;
    #5;
  end
endprogram
