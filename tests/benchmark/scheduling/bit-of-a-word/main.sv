// @measure: run
// @work: cycle
//
// Sixty-four bits of one word, each with a process reading it alone, and eight
// of them written per cycle, each by a process of its own at a position the
// source states. A write has to change one bit and find the one reader of it:
// what a design pays wherever a packed value is a bundle of control signals.
module Top;
  localparam int NUM_BITS = 64;
  localparam int NUM_WRITTEN = 8;

  int num_cycles;
  logic clk;
  logic [31:0] cycle_count;

  initial begin
    if (!$value$plusargs("work=%d", num_cycles)) num_cycles = 1000;
  end

  initial begin
    cycle_count = 0;
    clk = 0;
    forever #5 clk = ~clk;
  end

  always @(posedge clk) cycle_count <= cycle_count + 1;

  logic [NUM_BITS-1:0] control;
  logic [31:0] seen [0:NUM_BITS-1];

  genvar gi;
  generate
    for (gi = 0; gi < NUM_WRITTEN; gi++) begin : writer
      always_comb control[gi*8] = cycle_count[gi%2];
    end
    for (gi = 0; gi < NUM_BITS; gi++) begin : reader
      initial seen[gi] = 0;
      always @(control[gi]) seen[gi] = seen[gi] + 1;
    end
  endgenerate

  always @(posedge clk) begin
    if (cycle_count == 32'(num_cycles)) begin
      $display("bit-of-a-word done: seen[0]=%0d, cycles=%0d", seen[0],
               cycle_count);
      $finish;
    end
  end
endmodule
