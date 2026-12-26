// LRM 4.7 lets what one edge wakes run in any order, so where two procedures
// schedule an update of one variable at one edge, either may be made last. Lyra
// takes the two in the same order at every edge, so the variable does not
// alternate between them as their inputs change and stand still.
module Top;
  logic clk = 0;
  logic en = 0;
  int x, y;

  always @(posedge clk) x <= 0;
  always @(posedge clk) if (en) x <= 1;

  // The two reach one part of it, the one by naming the whole.
  always @(posedge clk) y <= 0;
  always @(posedge clk) if (en) y[7:4] <= 1;

  int x_enabled, y_enabled;

  initial begin
    for (int round = 0; round < 4; round++) begin
      en = 1;
      for (int edges = 0; edges < 4; edges++) begin
        #1 clk = 1;
        #1 clk = 0;
        if (round == 0 && edges == 0) begin
          x_enabled = x;
          y_enabled = y;
        end
        if (x !== x_enabled)
          $fatal(1, "round %0d edge %0d left x %0d, not %0d", round, edges, x,
                 x_enabled);
        if (y !== y_enabled)
          $fatal(1, "round %0d edge %0d left y %0d, not %0d", round, edges, y,
                 y_enabled);
      end
      en = 0;
      repeat (3) begin
        #1 clk = 1;
        #1 clk = 0;
      end
      if (x !== 0 || y !== 0)
        $fatal(1, "round %0d left %0d and %0d disabled", round, x, y);
    end
    $display("All checks passed");
  end
endmodule
