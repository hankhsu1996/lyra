// A cycle delay waits for the number of events its count is, and the count "can
// be any SystemVerilog expression that evaluates to a non-negative integer
// value" (LRM 14.11), so its own width and signedness say what the number is:
// 2**32 + 1 is not 1, and an unsigned 2**31 is not negative. The same holds of
// a synchronous drive's cycle delay (LRM 14.16), of a block of the driving
// scope or of one reached through an instance.
interface Bus (input logic clk);
  logic [7:0] v = 0;
  clocking cb @(posedge clk);
    output v;
  endclocking
endinterface

module Top;
  logic clk = 0;
  always #10 clk = ~clk;  // rises at 10, 30, 50, ...

  logic [32:0] past_32_bits = 33'h1_0000_0001;
  bit [31:0] top_bit = 32'h8000_0000;
  logic [99:0] past_64_bits = 100'h1_0000_0000_0000_0000;
  logic [99:0] wide_two = 2;

  logic [7:0] a = 0, b = 0, c = 0, d = 0;
  default clocking cb @(posedge clk);
    output a, b, c, d;
  endclocking
  Bus bus (clk);
  Bus near (clk);

  bit past_32_bits_ended = 0, top_bit_ended = 0, past_64_bits_ended = 0;
  initial begin
    ##(past_32_bits);
    past_32_bits_ended = 1;
  end
  initial begin
    ##(top_bit);
    top_bit_ended = 1;
  end
  initial begin
    ##(past_64_bits);
    past_64_bits_ended = 1;
  end

  time wide_two_ended = 0;
  initial begin
    #5;
    ##(wide_two);
    wide_two_ended = $time;  // 30
  end

  logic [7:0] d_at_29, d_at_31;
  bit done = 0;
  initial begin
    #5;
    cb.a <= ##(past_32_bits) 8'h01;
    cb.b <= ##(top_bit) 8'h02;
    cb.c <= ##(past_64_bits) 8'h03;
    cb.d <= ##(wide_two) 8'h04;  // lands at 30
    bus.cb.v <= ##(past_32_bits) 8'h05;
    near.cb.v <= ##(wide_two) 8'h06;
    #24 d_at_29 = d;
    #2 d_at_31 = d;
    #200 done = 1;
    $finish;
  end

  final begin
    if (!done) $fatal(1, "the run ended early");
    if (past_32_bits_ended) $fatal(1, "a delay of 2**32 + 1 cycles ended");
    if (top_bit_ended) $fatal(1, "a delay of 2**31 cycles ended");
    if (past_64_bits_ended) $fatal(1, "a delay of 2**64 cycles ended");
    if (wide_two_ended !== 30) $fatal(1, "a 100-bit count of 2 ended at %0t, expected 30", wide_two_ended);
    if (a !== 0) $fatal(1, "a drive 2**32 + 1 cycles on landed: %h", a);
    if (b !== 0) $fatal(1, "a drive 2**31 cycles on landed: %h", b);
    if (c !== 0) $fatal(1, "a drive 2**64 cycles on landed: %h", c);
    if (d_at_29 !== 0) $fatal(1, "a drive 2 cycles on landed early: %h", d_at_29);
    if (d_at_31 !== 8'h04) $fatal(1, "a drive 2 cycles on left %h, expected 04", d_at_31);
    if (bus.v !== 0) $fatal(1, "a drive of an instance's block 2**32 + 1 cycles on landed: %h", bus.v);
    if (near.v !== 8'h06) $fatal(1, "a drive of an instance's block left %h, expected 06", near.v);
    $display("All checks passed");
  end
endmodule
