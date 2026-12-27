// @measure: run
// @work: cycle
//
// Two hundred and fifty-six generate blocks, each asserting over two signals of
// its own that change at every clock. An assertion reads its operands as the
// time slot began (LRM 16.5.1), so a cycle here pays, in each block, for
// writing two sampled variables and reading what they held before.
module Top;
  localparam int BLOCKS = 256;

  int num_cycles;
  logic clk;
  int cycle_count;

  initial begin
    if (!$value$plusargs("work=%d", num_cycles)) num_cycles = 1000;
  end

  initial begin
    clk = 0;
    cycle_count = 0;
    forever #5 clk = ~clk;
  end

  for (genvar i = 0; i < BLOCKS; i++) begin : blocks
    logic [31:0] sent = i;
    logic [31:0] received = i;
    always_ff @(posedge clk) begin
      sent <= sent + 1;
      received <= received + 1;
    end
    assert property (@(posedge clk) sent == received)
      else $fatal(1, "block %0d: %0d and %0d", i, $sampled(sent), $sampled(received));
  end

  always @(posedge clk) begin
    cycle_count <= cycle_count + 1;
    if (cycle_count == num_cycles) begin
      $display("assertions-in-many-blocks done: %0d cycles", cycle_count);
      $finish;
    end
  end
endmodule
