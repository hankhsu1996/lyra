// @measure: run
// @work: cycle
//
// A thousand instances of a module holding a chain of four continuous
// assignments whose last also reads the module's input, written last stage
// first, every input changing every cycle. With its sibling, which differs
// only in how many instances the design holds, this says what a cycle costs
// per instance.
module Lane (
    input logic [31:0] in,
    output wire [31:0] out
);
  wire [31:0] s1, s2, s3;
  assign out = s3 ^ (s3 >> 3) ^ in;
  assign s3 = s2 + 32'h9e3779b9;
  assign s2 = s1 ^ (s1 << 5);
  assign s1 = in + 32'd7;
endmodule

module Top;
  localparam int INSTANCES = 1000;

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

  logic [31:0] in [0:INSTANCES-1];
  wire [31:0] out [0:INSTANCES-1];

  always_ff @(posedge clk or negedge rst_n) begin
    if (!rst_n) begin
      for (int i = 0; i < INSTANCES; i++) in[i] <= 32'(i);
    end else begin
      for (int i = 0; i < INSTANCES; i++) in[i] <= in[i] + 1;
    end
  end

  Lane lanes [0:INSTANCES-1] (.in(in), .out(out));

  always @(posedge clk) begin
    if (cycle_count == 32'(num_cycles)) begin
      logic [31:0] reduced;
      reduced = '0;
      for (int i = 0; i < INSTANCES; i++) reduced = reduced ^ out[i];
      $display("module-instances done: reduced=%0h, cycles=%0d", reduced,
               cycle_count);
      $finish;
    end
  end
endmodule
