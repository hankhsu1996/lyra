// A force made as the run starts stands until it is released, whatever runs
// beneath it (LRM 10.6.2). A net and a variable a continuous assignment drives
// then show what their driver gives now, and a variable a procedure assigns
// keeps the forced value until the procedure next assigns it, though the value
// it is then given is the one it was given last. The same holds of a net of a
// type no net type resolves, a real input port (LRM 6.6.7, 23.2.2.3), and where
// the value forced is the one that was there.
module Behind (
    input real given
);
  real seen;
  assign seen = given;
endmodule

module Top;
  logic gate = 1'b0;
  logic [3:0] a = 4'd4, b = 4'd4;
  logic [3:0] by_assign, by_comb, by_latch;
  wire [3:0] by_net;
  real x = 1.5, y = 1.5;

  assign by_assign = gate ? a : b;
  always_comb by_comb = gate ? a : b;
  always_latch if (gate) by_latch = a;
  assign by_net = gate ? a : b;
  Behind behind (.given(gate ? x : y));

  task automatic Toggle();
    repeat (4) begin
      gate = 1'b1;
      #1;
      gate = 1'b0;
      #1;
    end
  endtask

  task automatic One(string at, string name, logic [3:0] got, expected);
    if (got !== expected)
      $fatal(1, "%s: %s was %0d, expected %0d", at, name, got, expected);
  endtask

  task automatic All(string at, logic [3:0] driven, comb, latch, real given);
    One(at, "by_assign", by_assign, driven);
    One(at, "by_net", by_net, driven);
    One(at, "by_comb", by_comb, comb);
    One(at, "by_latch", by_latch, latch);
    if (behind.seen != given)
      $fatal(1, "%s: given was %f, expected %f", at, behind.seen, given);
  endtask

  initial begin
    force by_assign = 4'd9;
    force by_net = 4'd9;
    force by_comb = 4'd9;
    force by_latch = 4'd9;
    force behind.given = 9.5;
    #1;
    Toggle();
    All("forced", 4'd9, 4'd9, 4'd9, 9.5);
    release by_assign;
    release by_net;
    release by_comb;
    release by_latch;
    release behind.given;
    #1;
    All("released", 4'd4, 4'd9, 4'd9, 1.5);
    gate = 1'b1;
    #1;
    All("assigned", 4'd4, 4'd4, 4'd4, 1.5);
    gate = 1'b0;
    #1;
    Toggle();

    // Forced to what is there, with the drivers and the procedures giving
    // something else beneath it.
    force by_assign = 4'd4;
    force by_net = 4'd4;
    force by_comb = 4'd4;
    force by_latch = 4'd4;
    force behind.given = 1.5;
    #1;
    Toggle();
    a = 4'd7;
    b = 4'd7;
    x = 2.5;
    y = 2.5;
    #1;
    Toggle();
    All("forced to the same", 4'd4, 4'd4, 4'd4, 1.5);
    release by_assign;
    release by_net;
    release by_comb;
    release by_latch;
    release behind.given;
    #1;
    All("released to another", 4'd7, 4'd4, 4'd4, 2.5);
    gate = 1'b1;
    #1;
    All("assigned another", 4'd7, 4'd7, 4'd7, 2.5);
    Toggle();
    All("settled", 4'd7, 4'd7, 4'd7, 2.5);
    a = 4'd2;
    x = 3.5;
    gate = 1'b1;
    #1;
    All("moved", 4'd2, 4'd2, 4'd2, 3.5);
    $display("All checks passed");
  end
endmodule
