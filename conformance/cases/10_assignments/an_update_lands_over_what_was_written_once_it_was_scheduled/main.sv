// A nonblocking assignment evaluates its right-hand side as it executes and
// updates its target in the NBA region of the time step (LRM 10.4.2, 4.4.2.4),
// so the update lands over whatever a blocking assignment gave the target
// between the two, and gives what the right-hand side held at the first. That
// holds of a procedure a bit triggers however often the bit moved before with
// nothing to show for it. A blocking assignment leaves nothing to land.
module Cells #(int COUNT = 1);
  logic gate = 1'b0;
  logic [3:0] d = 4'd3;
  logic [3:0] scheduled[COUNT], gated[COUNT], assigned[COUNT];

  for (genvar i = 0; i < COUNT; i++) begin : cell_of
    always @(gate) scheduled[i] <= d;
    always @(gate or d) if (gate) gated[i] <= d;
    always @(gate) assigned[i] = d;
  end

  task automatic One(string name, int i, logic [3:0] got, expected);
    if (got !== expected)
      $fatal(1, "%s[%0d] of %0d was %b, expected %b", name, i, COUNT, got,
             expected);
  endtask

  task automatic Write(logic [3:0] to);
    foreach (scheduled[i]) begin
      scheduled[i] = to;
      gated[i] = to;
      assigned[i] = to;
    end
  endtask

  task automatic Hold(logic [3:0] by_scheduled, by_gated, by_assigned);
    foreach (scheduled[i]) begin
      One("scheduled", i, scheduled[i], by_scheduled);
      One("gated", i, gated[i], by_gated);
      One("assigned", i, assigned[i], by_assigned);
    end
  endtask

  // Every value is what it will be given again, at the bit's 0 and at its 1.
  task automatic Settle();
    repeat (8) begin
      gate = 1'b1;
      #1;
      gate = 1'b0;
      #1;
    end
    Hold(d, d, d);
  endtask

  task automatic Run();
    // Written between the change of the bit and the update.
    Settle();
    gate = 1'b1;
    #0 Write(4'd9);
    Hold(4'd9, 4'd9, 4'd9);
    #1 Hold(4'd3, 4'd3, 4'd9);

    // The bit moves again before the first update lands.
    gate = 1'b0;
    #1 Settle();
    gate = 1'b1;
    #0 gate = 1'b0;
    #0 Write(4'd9);
    #1 Hold(4'd3, 4'd3, 4'd9);

    // Written between the two changes of the bit, and not after.
    gate = 1'b1;
    #1 Settle();
    gate = 1'b1;
    #0 Write(4'd9);
    gate = 1'b0;
    #1 Hold(4'd3, 4'd3, 4'd3);

    // What the right-hand side reads moves before the update lands, which still
    // gives what it read.
    Settle();
    gate = 1'b1;
    #0 gate = 1'b0;
    #0 d = 4'd12;
    #1 Hold(4'd3, 4'd3, 4'd3);

    // The bit moves once more, reading the new value, and the last update
    // stands.
    d = 4'd3;
    #1 Settle();
    gate = 1'b1;
    #0 d = 4'd6;
    #0 gate = 1'b0;
    #0 Write(4'd9);
    #1 Hold(4'd6, 4'd6, 4'd9);
  endtask
endmodule

module Top;
  Cells #(.COUNT(1)) one ();
  Cells #(.COUNT(3)) few ();
  Cells #(.COUNT(40)) many ();

  initial begin
    // Past the first change each cell may see, at time zero.
    #1;
    one.Run();
    few.Run();
    many.Run();
    $display("All checks passed");
  end
endmodule
