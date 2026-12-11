// @measure: run
// @work: cycle
//
// A hundred lanes of combinational logic, each a chain of four continuous
// assignments whose last also reads the lane's input, written last stage
// first; every lane's input changes per cycle. With its two siblings, which
// differ only in how many lanes a cycle reaches, this says whether a cycle
// costs the logic it reaches or all of it.
module Top;
  localparam int LANES = 100;
  localparam int REACHED = LANES;

  int num_cycles;
  logic clk;
  logic rst_n;

  initial begin
    if (!$value$plusargs("work=%d", num_cycles)) num_cycles = 1000;
  end

  initial begin
    clk = 0;
    forever #5 clk = ~clk;
  end

  initial begin
    rst_n = 0;
    #20 rst_n = 1;
  end

  logic [31:0] cycle_count;
  always_ff @(posedge clk or negedge rst_n) begin
    if (!rst_n)
      cycle_count <= 0;
    else
      cycle_count <= cycle_count + 1;
  end

  logic [31:0] in [0:LANES-1];
  wire [31:0] out [0:LANES-1];

  always_ff @(posedge clk or negedge rst_n) begin
    if (!rst_n) begin
      for (int i = 0; i < LANES; i++) in[i] <= 32'(i);
    end else begin
      for (int i = 0; i < REACHED; i++) in[i] <= in[i] + 1;
    end
  end

  genvar gi;
  generate
    for (gi = 0; gi < LANES; gi++) begin : lane
      wire [31:0] s1, s2, s3;
      assign out[gi] = s3 ^ (s3 >> 3) ^ in[gi];
      assign s3 = s2 + 32'h9e3779b9;
      assign s2 = s1 ^ (s1 << 5);
      assign s1 = in[gi] + 32'(gi);
    end
  endgenerate

  always @(posedge clk) begin
    if (cycle_count == 32'(num_cycles)) begin
      logic [31:0] reduced;
      reduced = '0;
      for (int i = 0; i < LANES; i++) reduced = reduced ^ out[i];
      $display("comb-reached done: reduced=%0h, cycles=%0d", reduced,
               cycle_count);
      $finish;
    end
  end
endmodule
