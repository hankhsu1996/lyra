// Concurrent assertions whose ranges end at N: a delay range, a repetition of
// a sequence, a goto repetition and a property operator over time (LRM 16.7,
// 16.9.2, 16.12.11). A bound is a number the property states, so each
// assertion is stated once whatever the bound.
module Top #(parameter int N = 4);
  logic clk = 0, a = 0, b = 0;

  always #1 clk = ~clk;

  a_delay: assert property (@(posedge clk) a |-> ##[1:N] b);
  a_repeated: assert property (@(posedge clk) a |-> (a ##1 b)[*1:N]);
  a_goto: assert property (@(posedge clk) a |-> b[->1:N]);
  a_always: assert property (@(posedge clk) a |-> always [0:N] b);

  initial #20 $finish;
endmodule
