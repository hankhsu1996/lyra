// N clock gates on one clock, each a latch open while the clock is low and a
// continuous assignment of the clock where the latch lets it through (LRM
// 9.2.2.3, 10.3), and one procedure that runs the clock long enough for every
// gate, shut throughout, to be left out of its changes. Every gate is one block
// of one loop, so a step adds no code. A gate's latch and its assignment rest
// on one clock and one enable, so they run as one process. What the run holds
// for each gate is held to a bound: that process, the waits it builds, the
// scope and the variable of the block, the inputs it may stop waiting for with
// what the result of each of the two rests on, and what tells it of a change of
// the two variables it writes.
// @each-adds: hir.members read, hir.entries walked,
// @each-adds: held.bytes after ranking at most 1060 along llvm,
// @each-adds: held.most bytes while ranking at most 1130 along llvm,
// @each-adds: held.most bytes while not ranking at most 1060 along llvm
module Top #(parameter int N = 4);
  logic clk = 0, en = 0;
  logic gated[N];
  for (genvar i = 0; i < N; i++) begin : gate
    logic held;
    always_latch if (!clk) held = en;
    assign gated[i] = clk & held;
  end
  initial repeat (20) #1 clk = ~clk;
endmodule
