// An input port with no port kind is a net (LRM 23.2.2.3), and no net may be of
// a real type (LRM 6.7.1), so a real port written that way is forbidden text.
// Lyra runs it as a net its one driver decides, so a sampled read of it
// answers as one of any net does: its type's default, 0.0, at time zero (LRM
// 16.5.1, 6.8 Table 6-7), and what the port held before the time slot from then
// on. Both ports take one variable, which changes at every edge, and only
// `level` is forced, from the edge at 15 to the one at 25.
module Watch (
    input clk,
    input real level,
    input real again
);
  int edges = 0;
  real at_zero_level;
  real at_zero_again;
  real seen_level[4];
  real seen_again[4];

  initial begin
    #0;
    at_zero_level = $sampled(level);
    at_zero_again = $sampled(again);
  end

  always @(posedge clk) begin
    edges = edges + 1;
    if (edges <= 4) begin
      seen_level[edges-1] = $sampled(level);
      seen_again[edges-1] = $sampled(again);
    end
  end

  always @(posedge clk)
    if ($time == 15) force level = 9.25;
    else if ($time == 25) release level;
endmodule

module Top;
  logic clk = 0;
  real height = 1.5;

  Watch watch (
      .clk  (clk),
      .level(height),
      .again(height)
  );

  always #5 clk = ~clk;

  always @(posedge clk) height = height + 1.0;

  initial #40 $finish;

  real expect_level[4] = '{1.5, 2.5, 9.25, 4.5};
  real expect_again[4] = '{1.5, 2.5, 3.5, 4.5};

  final begin
    if (watch.edges < 4)
      $fatal(1, "the clock reached %0d edges, expected 4", watch.edges);
    if (watch.at_zero_level != 0.0 || watch.at_zero_again != 0.0)
      $fatal(1, "the sampled values at time zero were %f and %f, expected 0.0",
             watch.at_zero_level, watch.at_zero_again);
    for (int e = 0; e < 4; e++)
      if (watch.seen_level[e] != expect_level[e] ||
          watch.seen_again[e] != expect_again[e])
        $fatal(1, "edge %0d sampled %f and %f, expected %f and %f", e + 1,
               watch.seen_level[e], watch.seen_again[e], expect_level[e],
               expect_again[e]);
    $display("All checks passed");
  end
endmodule
