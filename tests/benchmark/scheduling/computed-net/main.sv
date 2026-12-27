// @measure: run
// @work: cycle
//
// Sixty-four nets, each driven by one continuous assignment of a computed
// value, all changing every cycle: a quarter of them one word, a quarter wider
// than a word, and the rest unpacked structures of two sizes. Each net's driver
// decides it alone and gives a value of its type, so a change costs the
// computation and one store of the value (LRM 10.3.2, 6.6.1): what a design
// pays for every `assign` onto a wire nothing waits on.
module Top;
  localparam int NUM_NETS = 16;

  typedef struct {
    logic [31:0] address;
    logic [7:0] mask;
  } request_t;
  typedef struct {
    logic [127:0] data;
    logic [31:0] address;
    logic [15:0] mask;
    logic [7:0] id;
  } burst_t;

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

  genvar gi;
  generate
    for (gi = 0; gi < NUM_NETS; gi++) begin : driven
      wire logic [31:0] word;
      wire logic [127:0] wide;
      wire request_t request;
      wire burst_t burst;
      assign word = cycle_count ^ 32'(gi);
      assign wide = {4{cycle_count}} ^ 128'(gi);
      assign request = '{cycle_count ^ 32'(gi), cycle_count[7:0]};
      assign burst = '{{4{cycle_count}}, cycle_count ^ 32'(gi),
                       cycle_count[15:0], cycle_count[7:0]};
    end
  endgenerate

  always @(posedge clk) begin
    if (cycle_count == 32'(num_cycles)) begin
      $display("computed-net done: %h %h %h %h, cycles=%0d",
               driven[1].word, driven[2].wide, driven[3].request.address,
               driven[4].burst.data, cycle_count);
      $finish;
    end
  end
endmodule
