// The sampled value of part of a variable is that part of the variable's
// sampled value (LRM 16.5.1), however the part is named: by a select written
// at the read, or by an input port of the variable kind connected to an element
// or a member, whose own value follows that part continuously (LRM 23.3.3).
//
// On each positive edge `mem[2]` advances by one and `pair.b` by two, by
// nonblocking assignments, so at the k-th edge they held k - 1 and 2 * (k - 1)
// when the slot began. `mem[0]` is written several times in each slot and ends
// it at 1, so from the second edge on it held 1 when the slot began, though it
// passes through 0 within the slot. Every read is a sampled read, so none
// depends on the order the procedures of a slot run in.
module Leaf (
    input var logic [7:0] element,
    input var logic [7:0] member,
    input logic clk
);
  int edges = 0;
  int wrong = 0;
  int failures = 0;

  always @(posedge clk) begin
    edges = edges + 1;
    if ($sampled(element) !== 8'(edges - 1)) wrong = wrong + 1;
    if ($sampled(member) !== 8'(2 * (edges - 1))) wrong = wrong + 1;
    if (edges >= 2 && $past(element) !== 8'(edges - 2)) wrong = wrong + 1;
  end

  assert property (@(posedge clk) edges >= 1 |-> element == $past(element) + 8'd1)
  else failures = failures + 1;
endmodule

module Top;
  typedef struct {
    logic [7:0] a;
    logic [7:0] b;
  } pair_t;

  logic clk = 0;
  logic [7:0] mem[4] = '{0, 0, 0, 0};
  pair_t pair = '{a: 0, b: 0};
  int index = 2;

  Leaf leaf (
      .element(mem[2]),
      .member(pair.b),
      .clk
  );

  always @(posedge clk) begin
    mem[2] <= mem[2] + 1;
    pair.b <= pair.b + 2;
  end

  always @(posedge clk) begin
    mem[0] = 1;
    mem[0] = 0;
    mem[0] = 1;
  end

  int edges = 0;
  int wrong = 0;

  always @(posedge clk) begin
    edges = edges + 1;
    if ($sampled(mem[index]) !== 8'(edges - 1)) wrong = wrong + 1;
    if ($sampled(mem[0]) !== (edges == 1 ? 8'd0 : 8'd1)) wrong = wrong + 1;
    if ($sampled(mem[1]) !== 8'd0) wrong = wrong + 1;
    if ($sampled(pair.a) !== 8'd0) wrong = wrong + 1;
  end

  always #1 clk = ~clk;
  initial #10 $finish;

  final begin
    if (edges != 5) $fatal(1, "the clock reached %0d positive edges, expected 5", edges);
    if (leaf.wrong != 0) $fatal(1, "%0d reads through the ports were wrong", leaf.wrong);
    if (leaf.failures != 0) $fatal(1, "the assertion failed %0d times", leaf.failures);
    if (wrong != 0) $fatal(1, "%0d reads of selects were wrong", wrong);
    $display("All checks passed");
  end
endmodule
