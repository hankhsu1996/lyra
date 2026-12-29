// The sampled value of a constant cast is the current value of its argument,
// where every other expression in an assertion reads the value its variables
// held in the Preponed region (LRM 16.5.1). So where a variable changes in the
// same time step as the clock's edge, before the Observed region, a cast of it
// reads the new value and a plain read the old one. The current value of a
// clocking block input is the one its block last sampled (LRM 14.13), whichever
// scope reads it, and not what its signal holds.
module Sampler (input logic clk);
  int v = 0;
  clocking cb @(posedge clk);
    input #1step v;
  endclocking
endmodule

module Top;
  logic clk = 0;
  logic a = 0;
  Sampler sampler (clk);
  int own = 0;
  clocking cb @(posedge clk);
    input #1step own;
  endclocking

  // The edge at 10 samples 1, and both signals hold 2 from 12 on.
  initial begin
    #5 sampler.v = 1;
    own = 1;
    #7 sampler.v = 2;
    own = 2;
    #1;
    if ($sampled(const'(sampler.cb.v)) !== 1)
      $fatal(1, "a cast of another scope's input read %0d, expected 1",
             $sampled(const'(sampler.cb.v)));
    if ($sampled(const'(cb.own)) !== 1)
      $fatal(1, "a cast of an input read %0d, expected 1",
             $sampled(const'(cb.own)));
  end

  int cast_fails = 0;
  int plain_fails = 0;

  initial begin
    #10 clk = 1;
    a = 1;
  end

  as_now: assert property (@(posedge clk) const'(a)) else cast_fails++;
  as_sampled: assert property (@(posedge clk) a) else plain_fails++;

  initial #15 $finish;

  final begin
    if (cast_fails !== 0)
      $fatal(1, "the cast read the old value %0d times", cast_fails);
    if (plain_fails !== 1)
      $fatal(1, "the plain read failed %0d times, expected 1", plain_fails);
    $display("All checks passed");
  end
endmodule
