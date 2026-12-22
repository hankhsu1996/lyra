// A variable that a continuous assignment drives with the whole of another
// object has a sampled value of its own (LRM 16.5.1): the value it showed in
// the Preponed region of the time slot, and at time zero its own default
// sampled value, the default of its type, whatever the object it is driven
// from held then.
//
// `count` advances by a nonblocking assignment on each positive edge, so at the
// k-th edge every name of it held k - 1 when the slot began, whichever order
// the procedures of that slot run in. Three variables are driven from a
// `count`: `seen` through the port the counter drives with an assignment,
// `deep` through a port driven in turn through its own child's port, and `v`
// from an input port that `seen` drives. Each is read by every kind of sampled
// read, and nothing reads `count` itself.
module Counter (
    input logic clk,
    output logic [3:0] q
);
  logic [3:0] count = 0;
  always @(posedge clk) count <= count + 1;
  assign q = count;
endmodule

module Wrapper (
    input logic clk,
    output logic [3:0] q
);
  Counter inner (
      .clk,
      .q
  );
endmodule

module PassOn (
    input logic clk,
    input logic [3:0] p
);
  logic [3:0] v;
  assign v = p;

  int edges = 0;
  int wrong = 0;

  always @(posedge clk) begin
    edges = edges + 1;
    if (edges >= 2 && $past(v) !== 4'(edges - 2)) wrong = wrong + 1;
  end
endmodule

module Top;
  logic clk = 0;
  logic [3:0] seen;
  logic [3:0] deep;

  Counter u (
      .clk,
      .q(seen)
  );
  Wrapper x (
      .clk,
      .q(deep)
  );
  PassOn w (
      .clk,
      .p(seen)
  );

  int edges = 0;
  int wrong = 0;
  int failures = 0;
  int clocked = 0;
  int clocked_wrong = 0;
  logic [3:0] seen_at_zero;
  logic [3:0] deep_at_zero;

  // Read after a delay of zero, once every connection has had its turn at time
  // zero whichever order the slot runs in, and still in the slot the default
  // answers for.
  initial begin
    #0;
    seen_at_zero = $sampled(seen);
    deep_at_zero = $sampled(deep);
  end

  always @(posedge clk) begin
    edges = edges + 1;
    if ($sampled(seen) !== 4'(edges - 1)) wrong = wrong + 1;
    if ($sampled(deep) !== 4'(edges - 1)) wrong = wrong + 1;
    if (edges >= 2 && $past(deep) !== 4'(edges - 2)) wrong = wrong + 1;
    if (edges >= 2 && $rose(seen[0]) !== ((edges - 1) % 2 == 1))
      wrong = wrong + 1;
    if (edges >= 2 && $stable(seen)) wrong = wrong + 1;
  end

  // The edge count read here is sampled too, so the k-th edge reads k - 1.
  assert property (@(posedge clk) edges >= 1 |-> seen == $past(seen) + 4'd1)
  else failures = failures + 1;

  clocking cb @(posedge clk);
    input #1step deep;
  endclocking

  always @(cb) begin
    clocked = clocked + 1;
    if (cb.deep !== 4'(clocked - 1)) clocked_wrong = clocked_wrong + 1;
  end

  always #1 clk = ~clk;
  initial #10 $finish;

  final begin
    if (edges != 5) $fatal(1, "the clock reached %0d positive edges, expected 5", edges);
    if (seen_at_zero !== 4'bx)
      $fatal(1, "the sampled value of seen at time zero was %b, expected x", seen_at_zero);
    if (deep_at_zero !== 4'bx)
      $fatal(1, "the sampled value of deep at time zero was %b, expected x", deep_at_zero);
    if (wrong != 0) $fatal(1, "%0d sampled reads were wrong", wrong);
    if (w.wrong != 0) $fatal(1, "%0d past values of v were wrong", w.wrong);
    if (failures != 0) $fatal(1, "the assertion failed %0d times", failures);
    if (clocked != 5 || clocked_wrong != 0)
      $fatal(1, "the clocking block sampled %0d times, %0d of them wrong", clocked,
             clocked_wrong);
    $display("All checks passed");
  end
endmodule
