// Concurrent assertions whose ranges end at N: delays, repetitions of a Boolean
// and of a sequence, a goto repetition and a property operator over time (LRM
// 16.7, 16.9.2, 16.12.11), alone, one after another, side by side in an
// `intersect` (LRM 16.9.6) and across the use of a local variable (LRM 16.10).
// A bound is a number the property states, so each assertion is stated once
// whatever the bound.
module Top #(parameter int N = 4);
  logic clk = 0, a = 0, b = 0, c = 0;
  int d = 0;

  always #1 clk = ~clk;

  property p_kept;
    int v;
    @(posedge clk) (a, v = d) |-> ##[1:N] b && d == v;
  endproperty

  a_exact: assert property (@(posedge clk) a |-> ##N b);
  a_delay: assert property (@(posedge clk) a |-> ##[1:N] b);
  a_held: assert property (@(posedge clk) a |-> b[*N] ##1 c);
  a_at_least: assert property (@(posedge clk) a |-> ##[N:$] b ##1 c);
  a_repeated: assert property (@(posedge clk) a |-> (a ##1 b)[*1:N]);
  a_goto: assert property (@(posedge clk) a |-> b[->1:N]);
  a_always: assert property (@(posedge clk) a |-> always [0:N] b);
  a_windows: assert property (@(posedge clk) a |-> ##[1:N] b ##[1:N] c);
  a_together: assert property (
      @(posedge clk) a |-> ##[1:N] b intersect c[->2:N]);
  a_kept: assert property (p_kept);

  initial #20 $finish;
endmodule
