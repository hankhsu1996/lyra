// A value chosen between `b` and a constant by another value worked out beside
// it from the same inputs (LRM 10.3.2, 11.4.11). While the choice is the
// constant, `b` changes any number of times and the result does not; once the
// choice moves to `b`, in one step with a change of `b`, the result follows
// every change of `b` after it. Each of the two is written as an assignment to
// a variable, one to a net, an `always_comb` and an `always_latch`.
module Follow #(parameter int CHANGES = 0) (output bit done);
  logic a = 0, b = 0;

  logic of_variable, from_variable;
  assign of_variable = a | (b ^ b);
  assign from_variable = of_variable ? b : 1'b0;

  wire of_net, from_net;
  assign of_net = a | (b ^ b);
  assign from_net = of_net ? b : 1'b0;

  logic of_comb, from_comb;
  always_comb of_comb = a | (b ^ b);
  always_comb if (of_comb) from_comb = b; else from_comb = 0;

  logic of_latch, from_latch;
  always_latch if (a | ~a) of_latch = a | (b ^ b);
  always_latch if (b | ~b) from_latch = of_latch ? b : 1'b0;

  task check(input logic expected);
    if ({from_variable, from_net, from_comb, from_latch} !== {4{expected}})
      $fatal(1, "after %0d changes, a=%b b=%b: %b %b %b %b", CHANGES, a, b,
             from_variable, from_net, from_comb, from_latch);
  endtask

  initial begin
    repeat (CHANGES) begin
      #1 b = ~b;
      #1 check(0);
    end
    #1 begin
      a = 1;
      b = 0;
    end
    #1 check(0);
    repeat (6) begin
      #1 b = ~b;
      #1 check(b);
    end
    #1 a = 0;
    #1 check(0);
    done = 1;
  end
endmodule

module Top;
  localparam int LONGEST = 40;
  bit [LONGEST-1:0] done;
  for (genvar i = 0; i < LONGEST; i++) begin : after
    Follow #(i) follow (done[i]);
  end
  initial begin
    #200;
    if (done !== '1) $fatal(1, "not every one ended: %b", done);
    $display("All checks passed");
  end
endmodule
