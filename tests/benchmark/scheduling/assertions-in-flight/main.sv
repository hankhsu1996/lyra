// @measure: run
// @work: cycle
//
// Two hundred and fifty-six generate blocks, each asserting what a signal of
// its own leads to at a later clock: at the next one, there under a disable
// condition, within three, and there by a value the attempt keeps. An attempt
// is in flight between two clocks, so a cycle here pays, in each block, for
// taking on the attempt that begins, moving those before it, and letting go of
// the ones answered.
module Top;
  localparam int BLOCKS = 256;

  int num_cycles;
  logic clk;
  logic rst;
  int cycle_count;
  int unsigned random_bits = 1;
  logic [BLOCKS-1:0] sent = '0;
  logic [BLOCKS-1:0] received = '0;

  initial begin
    if (!$value$plusargs("work=%d", num_cycles)) num_cycles = 1000;
  end

  initial begin
    clk = 0;
    cycle_count = 0;
    forever #5 clk = ~clk;
  end

  initial begin
    rst = 1;
    #20 rst = 0;
  end

  always_ff @(posedge clk) begin
    random_bits <= random_bits * 32'd1664525 + 32'd1013904223;
    sent <= {BLOCKS / 32{random_bits}} & {BLOCKS / 32{random_bits >> 3}};
    received <= sent;
  end

  for (genvar i = 0; i < BLOCKS; i++) begin : blocks
    property arrives_as_sent;
      logic value;
      @(posedge clk) (1'b1, value = sent[i]) |=> received[i] == value;
    endproperty

    if (i % 4 == 0)
      assert property (@(posedge clk) sent[i] |=> received[i])
        else $fatal(1, "block %0d: not at the next clock", i);
    else if (i % 4 == 1)
      assert property (@(posedge clk) disable iff (rst) sent[i] |=> received[i])
        else $fatal(1, "block %0d: not at the next clock", i);
    else if (i % 4 == 2)
      assert property (@(posedge clk) sent[i] |-> ##[1:3] received[i])
        else $fatal(1, "block %0d: not within three clocks", i);
    else
      assert property (arrives_as_sent)
        else $fatal(1, "block %0d: another value arrived", i);
  end

  always @(posedge clk) begin
    cycle_count <= cycle_count + 1;
    if (cycle_count == num_cycles) begin
      $display("assertions-in-flight done: %0d cycles", cycle_count);
      $finish;
    end
  end
endmodule
