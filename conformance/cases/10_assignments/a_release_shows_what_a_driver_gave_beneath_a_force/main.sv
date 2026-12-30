// A force overrides every driver of its target until it is released. A net and
// a variable a continuous assignment drives then show what the driver gives,
// and a variable a procedure assigns keeps the forced value until the procedure
// next assigns it (LRM 10.6.2). What a driver gave while the force stood
// counts, and a procedure assigns again at the next change of what it waits
// for, however often its inputs moved before with nothing to show. A force and
// a release of an input are changes of it like any other.
module Cells #(int COUNT = 1);
  logic gate, forced_gate;
  logic [3:0] a, b;
  logic [3:0] driven[COUNT], procedural[COUNT], latched[COUNT];
  wire [3:0] net[COUNT];
  logic [3:0] behind_forced[COUNT];
  event hold, free;

  for (genvar i = 0; i < COUNT; i++) begin : cell_of
    logic [3:0] y_assign, y_comb, y_latch;
    wire [3:0] y_net;
    assign y_assign = gate ? a : b;
    always_comb y_comb = gate ? a : b;
    always_latch if (gate) y_latch = a;
    assign y_net = gate ? a : b;
    assign driven[i] = y_assign;
    assign procedural[i] = y_comb;
    assign latched[i] = y_latch;
    assign net[i] = y_net;
    assign behind_forced[i] = forced_gate ? a : b;

    always @(hold) begin
      force y_assign = 4'd9;
      force y_comb = 4'd9;
      force y_latch = 4'd9;
      force y_net = 4'd9;
    end
    always @(free) begin
      release y_assign;
      release y_comb;
      release y_latch;
      release y_net;
    end
  end

  task automatic Step(logic to);
    gate = to;
    forced_gate = to;
    #1;
  endtask

  task automatic One(string at, string name, int i, logic [3:0] got, expected);
    if (got !== expected)
      $fatal(1, "%s: %s[%0d] of %0d was %0d, expected %0d", at, name, i, COUNT,
             got, expected);
  endtask

  task automatic All(string at, logic [3:0] of_driver, of_procedure, of_latch);
    for (int i = 0; i < COUNT; i++) begin
      One(at, "driven", i, driven[i], of_driver);
      One(at, "net", i, net[i], of_driver);
      One(at, "procedural", i, procedural[i], of_procedure);
      One(at, "latched", i, latched[i], of_latch);
    end
  endtask

  task automatic Behind(string at, logic [3:0] expected);
    for (int i = 0; i < COUNT; i++)
      One(at, "behind_forced", i, behind_forced[i], expected);
  endtask

  // Moves the bit over and over, ending at 0.
  task automatic Toggle();
    repeat (8) begin
      Step(1'b1);
      Step(1'b0);
    end
  endtask

  task automatic Run();
    a = 4'd4;
    b = 4'd4;
    Step(1'b0);
    Toggle();
    All("before", 4'd4, 4'd4, 4'd4);

    // Released with nothing moved beneath, then assigned again.
    ->hold;
    #1;
    All("forced", 4'd9, 4'd9, 4'd9);
    ->free;
    #1;
    All("released", 4'd4, 4'd9, 4'd9);
    Step(1'b1);
    All("assigned again", 4'd4, 4'd4, 4'd4);
    Toggle();

    // The drivers move beneath the force and settle there.
    ->hold;
    #1;
    Toggle();
    a = 4'd6;
    b = 4'd6;
    #1;
    Toggle();
    All("still forced", 4'd9, 4'd9, 4'd9);
    ->free;
    #1;
    All("released once settled", 4'd6, 4'd9, 4'd9);
    Step(1'b1);
    All("open", 4'd6, 4'd6, 4'd6);

    // Held again, with only the side not chosen moved.
    ->hold;
    #1;
    b = 4'd1;
    #1;
    ->free;
    #1;
    All("released at 1", 4'd6, 4'd9, 4'd9);
    Step(1'b0);
    All("at 0", 4'd1, 4'd1, 4'd9);

    // The drivers give another value at each change of the bit, which the force
    // hides, over and over.
    ->hold;
    #1;
    a = 4'd7;
    b = 4'd2;
    #1;
    repeat (20) Toggle();
    All("hidden", 4'd9, 4'd9, 4'd9);
    Step(1'b1);
    ->free;
    #1;
    All("released after hidden", 4'd7, 4'd9, 4'd9);
    Step(1'b0);
    All("shown at 0", 4'd2, 4'd2, 4'd9);
    a = 4'd6;
    #1;

    // The bit itself is forced and let go again, keeping the value it was
    // forced to until it is next assigned.
    b = 4'd6;
    Toggle();
    b = 4'd1;
    #1;
    force forced_gate = 1'b1;
    #1;
    Behind("bit forced", 4'd6);
    forced_gate = 1'b0;
    a = 4'd3;
    #1;
    Behind("input moved", 4'd3);
    release forced_gate;
    #1;
    Behind("bit released", 4'd3);
    forced_gate = 1'b0;
    #1;
    Behind("bit assigned", 4'd1);
  endtask
endmodule

module Top;
  Cells #(.COUNT(1)) one ();
  Cells #(.COUNT(3)) few ();
  Cells #(.COUNT(40)) many ();

  initial begin
    one.Run();
    few.Run();
    many.Run();
    $display("All checks passed");
  end
endmodule
