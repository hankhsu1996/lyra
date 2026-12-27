// @measure: run
// @work: cycle
//
// The clock of a sixteen-stage pipeline gated onto a net by a continuous
// assignment, as a clock gate and a clock tree do it, and handed to every stage
// through its port. A cycle pays two changes of the net, each reaching every
// port joined to it, beside the flops the edge runs.
module stage (
  input  wire         clk,
  input  logic [31:0] data_in,
  output logic [31:0] data_out
);
  always_ff @(posedge clk) data_out <= data_in + 32'd1;
endmodule

module Top;
  localparam int NUM_STAGES = 16;

  int num_cycles;
  logic clk;
  logic enable;

  initial begin
    if (!$value$plusargs("work=%d", num_cycles)) num_cycles = 1000;
  end

  initial begin
    clk = 0;
    forever #5 clk = ~clk;
  end

  initial begin
    enable = 0;
    #22 enable = 1;
  end

  wire gated;
  assign gated = clk & enable;

  logic [31:0] data[NUM_STAGES + 1];
  int cycle_count = 0;
  always_ff @(posedge gated) begin
    data[0] <= 32'(cycle_count);
    cycle_count <= cycle_count + 1;
  end

  genvar gi;
  generate
    for (gi = 0; gi < NUM_STAGES; gi++) begin : pipeline
      stage s (.clk(gated), .data_in(data[gi]), .data_out(data[gi + 1]));
    end
  endgenerate

  always @(posedge gated) begin
    if (cycle_count == num_cycles) begin
      $display("clock-through-a-net done: data=%0d, cycles=%0d",
               data[NUM_STAGES], cycle_count);
      $finish;
    end
  end
endmodule
