// @measure: run
// @work: cycle
//
// A 64-bit port whose module passes each bit on to an instance of its own, and
// one bit of what drives it changed per cycle: once where that is the port's
// only driver, and once where a second one drives high impedance beside it.
// Each bit of a net is updated on its own (LRM 6.6.7), so a cycle costs the
// bit that changed, whatever the width of the port: what a design pays
// wherever a bus is handed down and taken apart.
module Leaf (
    input  logic in,
    output logic out
);
  assign out = ~in;
endmodule

module Parts (
    input  logic [63:0] in,
    output logic [63:0] out
);
  for (genvar i = 0; i < 64; i++) begin : each
    Leaf leaf (.in(in[i]), .out(out[i]));
  end
endmodule

module Top;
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

  // A row of an array, so a change of one of its bits is a change of what the
  // port's driver gives and not of a value the port could share.
  logic [1:0][63:0] rows;
  always_ff @(posedge clk or negedge rst_n) begin
    if (!rst_n)
      rows <= '0;
    else
      rows[0][cycle_count[5:0]] <= ~rows[0][cycle_count[5:0]];
  end

  logic [63:0] from_one;
  Parts one_driver (.in(rows[0]), .out(from_one));

  wire [63:0] shared;
  assign shared = rows[0];
  assign shared = 'z;
  logic [63:0] from_two;
  Parts two_drivers (.in(shared), .out(from_two));

  always @(posedge clk) begin
    if (cycle_count == 32'(num_cycles)) begin
      $display("port-passed-on-by-bits done: one=%h, two=%h, cycles=%0d",
               from_one, from_two, cycle_count);
      $finish;
    end
  end
endmodule
