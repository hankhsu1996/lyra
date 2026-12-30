// A process that a bit triggers follows everything it reads, however often the
// bit moved before with nothing to show for it: a latch takes its input again
// once it is open (LRM 9.2.2.3), a combinational procedure (LRM 9.2.2.2), a
// procedure with an implicit or a written list (LRM 9.4.2, 9.4.2.2) and a
// continuous assignment (LRM 10.3.2) hold what their inputs give, and an x or a
// z of the bit gives what each operator and statement makes of it (LRM 11.4.5,
// 11.4.8, 11.4.11, 12.4, 12.5).
module Cells #(int COUNT = 1);
  logic gate;
  logic [3:0] a, b;

  function automatic logic [3:0] Choose(logic by, logic [3:0] one, zero);
    return by ? one : zero;
  endfunction

  logic [3:0] latched[COUNT], anded[COUNT], ored[COUNT], chosen[COUNT];
  logic [3:0] branched[COUNT], cased[COUNT], matched[COUNT], implied[COUNT];
  logic [3:0] listed[COUNT], called[COUNT];

  for (genvar i = 0; i < COUNT; i++) begin : cell_of
    always_latch if (gate) latched[i] = a;
    assign anded[i] = {4{gate}} & a;
    assign ored[i] = {4{gate}} | a;
    assign chosen[i] = gate ? a : b;
    always_comb begin
      if (gate) branched[i] = a;
      else branched[i] = b;
    end
    always_comb begin
      case (gate)
        1'b0: cased[i] = b;
        1'b1: cased[i] = a;
        1'bx: cased[i] = 4'd13;
        default: cased[i] = 4'd14;
      endcase
    end
    assign matched[i] = (gate === 1'bz) ? a : b;
    always @* implied[i] = gate ? a : 4'd0;
    always @(gate or a) listed[i] = gate ? 4'd0 : a;
    assign called[i] = Choose(gate, a, b);
  end

  // What another process, waiting on what each form gives, makes of it.
  logic [3:0] shown[COUNT][10];
  for (genvar i = 0; i < COUNT; i++) begin : reader_of
    assign shown[i][0] = latched[i];
    assign shown[i][1] = anded[i];
    assign shown[i][2] = ored[i];
    assign shown[i][3] = chosen[i];
    assign shown[i][4] = branched[i];
    assign shown[i][5] = cased[i];
    assign shown[i][6] = matched[i];
    assign shown[i][7] = implied[i];
    assign shown[i][8] = listed[i];
    assign shown[i][9] = called[i];
  end

  string names[10] = '{"latched", "anded", "ored", "chosen", "branched",
                       "cased", "matched", "implied", "listed", "called"};

  // Drives the inputs and holds every cell to what each form gives: the forms
  // in the order they are declared above.
  task automatic Drive(logic to, logic [3:0] a_to, b_to, logic [3:0] expected[10]);
    gate = to;
    a = a_to;
    b = b_to;
    #1;
    for (int i = 0; i < COUNT; i++)
      for (int form = 0; form < 10; form++)
        if (shown[i][form] !== expected[form])
          $fatal(1, "%s[%0d] of %0d was %b, expected %b, gate %b a %b b %b",
                 names[form], i, COUNT, shown[i][form], expected[form], gate,
                 a, b);
  endtask

  task automatic Run();
    // Opened first, so that the latch holds what the check names.
    Drive(1'b1, 4'd0, 4'd0, '{4'd0, 4'd0, 4'd15, 4'd0, 4'd0, 4'd0, 4'd0, 4'd0, 4'd0, 4'd0});
    // Every form gives the same at 0 and at 1 but the ones the bit itself
    // shows in, over and over.
    repeat (6) begin
      Drive(1'b0, 4'd0, 4'd0, '{4'd0, 4'd0, 4'd0, 4'd0, 4'd0, 4'd0, 4'd0, 4'd0, 4'd0, 4'd0});
      Drive(1'b1, 4'd0, 4'd0, '{4'd0, 4'd0, 4'd15, 4'd0, 4'd0, 4'd0, 4'd0, 4'd0, 4'd0, 4'd0});
    end
    // An input moves while the bit is 1, and while it is 0.
    Drive(1'b1, 4'd15, 4'd0, '{4'd15, 4'd15, 4'd15, 4'd15, 4'd15, 4'd15, 4'd0, 4'd15, 4'd0, 4'd15});
    Drive(1'b0, 4'd15, 4'd0, '{4'd15, 4'd0, 4'd15, 4'd0, 4'd0, 4'd0, 4'd0, 4'd0, 4'd15, 4'd0});
    Drive(1'b0, 4'd5, 4'd3, '{4'd15, 4'd0, 4'd5, 4'd3, 4'd3, 4'd3, 4'd3, 4'd0, 4'd5, 4'd3});
    Drive(1'b1, 4'd5, 4'd3, '{4'd5, 4'd5, 4'd15, 4'd5, 4'd5, 4'd5, 4'd3, 4'd5, 4'd0, 4'd5});
    // Two equal inputs hide the bit again, and then x and z show.
    repeat (6) begin
      Drive(1'b0, 4'd15, 4'd15, '{4'd5, 4'd0, 4'd15, 4'd15, 4'd15, 4'd15, 4'd15, 4'd0, 4'd15, 4'd15});
      Drive(1'b1, 4'd5, 4'd5, '{4'd5, 4'd5, 4'd15, 4'd5, 4'd5, 4'd5, 4'd5, 4'd5, 4'd0, 4'd5});
      Drive(1'b0, 4'd5, 4'd5, '{4'd5, 4'd0, 4'd5, 4'd5, 4'd5, 4'd5, 4'd5, 4'd0, 4'd5, 4'd5});
    end
    repeat (6) begin
      Drive(1'b1, 4'd5, 4'd5, '{4'd5, 4'd5, 4'd15, 4'd5, 4'd5, 4'd5, 4'd5, 4'd5, 4'd0, 4'd5});
      Drive(1'b0, 4'd5, 4'd5, '{4'd5, 4'd0, 4'd5, 4'd5, 4'd5, 4'd5, 4'd5, 4'd0, 4'd5, 4'd5});
    end
    Drive(1'bx, 4'd5, 4'd5, '{4'd5, 4'b0x0x, 4'bx1x1, 4'd5, 4'd5, 4'd13, 4'd5, 4'b0x0x, 4'b0x0x, 4'd5});
    Drive(1'bz, 4'd5, 4'd3, '{4'd5, 4'b0x0x, 4'bx1x1, 4'b0xx1, 4'd3, 4'd14, 4'd5, 4'b0x0x, 4'b0x0x, 4'b0xx1});
    Drive(1'b0, 4'd5, 4'd3, '{4'd5, 4'd0, 4'd5, 4'd3, 4'd3, 4'd3, 4'd3, 4'd0, 4'd5, 4'd3});
    // Between x and z the bit makes no edge.
    Drive(1'bx, 4'd5, 4'd3, '{4'd5, 4'b0x0x, 4'bx1x1, 4'b0xx1, 4'd3, 4'd13, 4'd3, 4'b0x0x, 4'b0x0x, 4'b0xx1});
    Drive(1'bz, 4'd5, 4'd3, '{4'd5, 4'b0x0x, 4'bx1x1, 4'b0xx1, 4'd3, 4'd14, 4'd5, 4'b0x0x, 4'b0x0x, 4'b0xx1});
    // What tells only a z apart gives the same at 0 and at 1, over and over.
    repeat (200) begin
      Drive(1'b0, 4'd5, 4'd3, '{4'd5, 4'd0, 4'd5, 4'd3, 4'd3, 4'd3, 4'd3, 4'd0, 4'd5, 4'd3});
      Drive(1'b1, 4'd5, 4'd3, '{4'd5, 4'd5, 4'd15, 4'd5, 4'd5, 4'd5, 4'd3, 4'd5, 4'd0, 4'd5});
    end
    Drive(1'bz, 4'd5, 4'd3, '{4'd5, 4'b0x0x, 4'bx1x1, 4'b0xx1, 4'd3, 4'd14, 4'd5, 4'b0x0x, 4'b0x0x, 4'b0xx1});
    Drive(1'b1, 4'd6, 4'd3, '{4'd6, 4'd6, 4'd15, 4'd6, 4'd6, 4'd6, 4'd3, 4'd6, 4'd0, 4'd6});
  endtask
endmodule

module Top;
  Cells #(.COUNT(1)) one ();
  Cells #(.COUNT(3)) few ();
  Cells #(.COUNT(40)) many ();

  initial begin
    fork
      one.Run();
      few.Run();
      many.Run();
    join
    $display("All checks passed");
  end
endmodule
