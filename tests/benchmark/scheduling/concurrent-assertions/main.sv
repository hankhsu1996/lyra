// @measure: run
// @work: cycle
//
// Sixty-four concurrent assertions check an implication at every clock edge,
// under a disable condition, and none has an action of its own, so a cycle is
// dominated by beginning, advancing and ending one attempt of each rather than
// by anything the design computes.
module Top;
  localparam int NUM_ASSERTIONS = 64;

  int num_cycles;
  logic clk;
  logic rst;
  logic [1:0] count;

  initial begin
    if (!$value$plusargs("work=%d", num_cycles)) num_cycles = 1000;
  end

  initial begin
    clk = 0;
    forever #5 clk = ~clk;
  end

  initial begin
    rst = 1;
    #20 rst = 0;
  end

  always_ff @(posedge clk) count <= rst ? 2'd0 : count + 1;

  genvar gi;
  generate
    for (gi = 0; gi < NUM_ASSERTIONS; gi++) begin : check
      wire a = count[0];
      wire b = count[0] | count[1];
      p: assert property (@(posedge clk) disable iff (rst) a |-> b);
    end
  endgenerate

  logic [31:0] cycle_count;
  always_ff @(posedge clk) begin
    if (rst)
      cycle_count <= 0;
    else
      cycle_count <= cycle_count + 1;
  end

  always @(posedge clk) begin
    if (cycle_count == 32'(num_cycles)) begin
      $display("concurrent-assertions done: count=%0d, cycles=%0d", count,
               cycle_count);
      $finish;
    end
  end
endmodule
