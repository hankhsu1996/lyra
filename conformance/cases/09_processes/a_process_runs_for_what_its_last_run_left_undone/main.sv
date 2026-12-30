// A process triggered by a change runs then, and what it does follows from what
// it reads and from what it finds in its own targets (LRM 9.4.2, 9.2.2). One
// that reads what it writes does something else at each run, or stops doing
// anything until another process writes there. Two of its inputs that move
// together may hide each other, and one that moves alone shows. A target that
// passes through another value on its way back to the one it had has changed.
module Cells #(int COUNT = 1);
  logic gate = 1'b0, p = 1'b0, q = 1'b0;
  logic [3:0] a = 4'd6;

  int counted[COUNT] = '{default: 0};
  int turned[COUNT] = '{default: 0};
  logic turn[COUNT] = '{default: 1'b0};
  int filled[COUNT] = '{default: 0};
  logic [3:0] wrapped[COUNT] = '{default: 4'd3};
  logic [3:0] fixed[COUNT] = '{default: 4'd0};
  logic differ[COUNT], both[COUNT];
  logic [COUNT-1:0] part_of_one;
  logic [3:0] passing[COUNT];
  int passed[COUNT] = '{default: 0};

  for (genvar i = 0; i < COUNT; i++) begin : cell_of
    always @(gate) counted[i] = gate ? counted[i] : counted[i] + 1;
    always @(gate) if (!gate) turn[i] = !turn[i];
    always @(gate) if (filled[i] < 3) filled[i] = filled[i] + 1;
    always @(gate) if (gate && wrapped[i] == 4'd7) wrapped[i] = 4'd0;
    always @(gate) fixed[i] = 4'd5;
    assign differ[i] = p ^ q;
    always_comb both[i] = p & q & a[1];
    assign part_of_one[i] = p & q;
    always @(gate) begin
      passing[i] = 4'd0;
      passing[i] = a;
    end
    always @(passing[i]) passed[i]++;
  end

  // What another process, waiting on each target, makes of it.
  int shown_counted[COUNT], shown_filled[COUNT];
  logic shown_turn[COUNT], shown_differ[COUNT], shown_both[COUNT];
  logic shown_part[COUNT];
  logic [3:0] shown_wrapped[COUNT], shown_fixed[COUNT];
  for (genvar i = 0; i < COUNT; i++) begin : reader_of
    assign shown_counted[i] = counted[i];
    assign shown_filled[i] = filled[i];
    assign shown_turn[i] = turn[i];
    assign shown_differ[i] = differ[i];
    assign shown_both[i] = both[i];
    assign shown_part[i] = part_of_one[i];
    assign shown_wrapped[i] = wrapped[i];
    assign shown_fixed[i] = fixed[i];
  end

  task automatic Flip();
    gate = !gate;
    #1;
  endtask

  task automatic One(string name, int i, int got, expected);
    if (got !== expected)
      $fatal(1, "%s[%0d] of %0d was %0d, expected %0d", name, i, COUNT, got,
             expected);
  endtask

  task automatic Inputs(logic p_to, q_to);
    p = p_to;
    q = q_to;
    #1;
    for (int i = 0; i < COUNT; i++) begin
      One("differ", i, int'(shown_differ[i]), int'(p_to ^ q_to));
      One("both", i, int'(shown_both[i]), int'(p_to & q_to));
      One("part_of_one", i, int'(shown_part[i]), int'(p_to & q_to));
    end
  endtask

  task automatic Run();
    // Ends with the bit at 0, after as many falls as rises.
    #1;
    for (int falls = 1; falls <= 5; falls++) begin
      Flip();
      Flip();
      for (int i = 0; i < COUNT; i++) begin
        One("counted", i, shown_counted[i], falls);
        One("turn", i, int'(shown_turn[i]), falls % 2);
        One("filled", i, shown_filled[i], falls == 1 ? 2 : 3);
        One("wrapped", i, int'(shown_wrapped[i]), 3);
      end
    end

    // Written by another process once every run did nothing.
    foreach (filled[i]) filled[i] = 1;
    foreach (fixed[i]) fixed[i] = 4'd9;
    foreach (wrapped[i]) wrapped[i] = 4'd7;
    #1;
    foreach (fixed[i]) One("fixed", i, int'(shown_fixed[i]), 9);
    Flip();
    for (int i = 0; i < COUNT; i++) begin
      One("filled again", i, shown_filled[i], 2);
      One("fixed again", i, int'(shown_fixed[i]), 5);
      One("wrapped again", i, int'(shown_wrapped[i]), 0);
    end
    // The same at the bit's other value, where one of them does nothing yet.
    repeat (4) Flip();
    foreach (wrapped[i]) wrapped[i] = 4'd7;
    #1;
    Flip();
    foreach (wrapped[i]) One("wrapped at 0", i, int'(shown_wrapped[i]), 7);
    Flip();
    foreach (wrapped[i]) One("wrapped at 1", i, int'(shown_wrapped[i]), 0);

    // Every change has the target pass through 0.
    repeat (6) begin
      automatic int earlier[COUNT] = passed;
      Flip();
      foreach (passed[i])
        if (passed[i] == earlier[i])
          $fatal(1, "passing[%0d] of %0d changed and woke nothing", i, COUNT);
    end

    // Two inputs move together, over and over, and then each alone.
    repeat (6) begin
      Inputs(1'b1, 1'b1);
      Inputs(1'b0, 1'b0);
    end
    repeat (3) begin
      Inputs(1'b1, 1'b0);
      Inputs(1'b0, 1'b0);
      Inputs(1'b0, 1'b1);
      Inputs(1'b1, 1'b1);
      Inputs(1'b0, 1'b1);
      Inputs(1'b1, 1'b0);
    end
    // One moves there and back, over and over, beside one that stays.
    Inputs(1'b0, 1'b1);
    repeat (6) begin
      p = 1'b1;
      Inputs(1'b0, 1'b1);
    end
    Inputs(1'b1, 1'b1);
    repeat (6) begin
      p = 1'b0;
      Inputs(1'b1, 1'b1);
    end
    Inputs(1'b0, 1'b1);
    // One moves over and over behind the other, which opens at either value.
    Inputs(1'b0, 1'b0);
    repeat (5) begin
      Inputs(1'b1, 1'b0);
      Inputs(1'b0, 1'b0);
    end
    Inputs(1'b0, 1'b1);
    Inputs(1'b1, 1'b1);
    Inputs(1'b1, 1'b0);
    repeat (5) begin
      Inputs(1'b0, 1'b0);
      Inputs(1'b1, 1'b0);
    end
    Inputs(1'b1, 1'b1);
  endtask
endmodule

module Top;
  Cells #(.COUNT(1)) one ();
  Cells #(.COUNT(3)) few ();

  initial begin
    fork
      one.Run();
      few.Run();
    join
    $display("All checks passed");
  end
endmodule
