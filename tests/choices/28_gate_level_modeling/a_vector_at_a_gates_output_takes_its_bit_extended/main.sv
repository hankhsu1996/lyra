// "Primitive output and inout terminals shall be connected directly to 1-bit
// nets or 1-bit structural net expressions" (LRM 4.9.6), so a vector at a
// gate's output is no text the standard gives a meaning. The front end accepts
// it, and Lyra gives it the meaning of the nearest text allowed, a one-bit
// output port connected to the vector: a continuous assignment (LRM 23.3.3)
// whose one bit is extended to the vector's width (LRM 10.7), so its upper bits
// are driven with 0 whether the gate drives or not. A pull source computes no
// bit to extend and places its value on every bit (LRM 28.10).
module Top;
  logic d, en;

  wire [3:0] from_nand;
  nand (from_nand, d, en);
  wire high, low;
  nand ({high, low}, d, en);
  wire [3:0] from_bufif1;
  bufif1 (from_bufif1, d, en);
  wire [99:0] from_bufif1_wide;
  bufif1 (from_bufif1_wide, d, en);
  wire [3:0] pulled;
  pullup (pulled);
  assign pulled[1] = 1'b0;

  int failures = 0;

  task automatic expect_outputs(logic of_nand, logic of_bufif1);
    if (from_nand !== {3'b000, of_nand}) begin
      $display("nand(%b, %b) gave %b", d, en, from_nand);
      failures++;
    end
    if ({high, low} !== {1'b0, of_nand}) begin
      $display("nand(%b, %b) gave a concatenation %b%b", d, en, high, low);
      failures++;
    end
    if (from_bufif1 !== {3'b000, of_bufif1}) begin
      $display("bufif1(%b, %b) gave %b", d, en, from_bufif1);
      failures++;
    end
    if (from_bufif1_wide !== {99'b0, of_bufif1}) begin
      $display("bufif1(%b, %b) gave a wide net %b", d, en, from_bufif1_wide);
      failures++;
    end
  endtask

  initial begin
    d = 1'b1;
    en = 1'b0;
    #1 expect_outputs(1'b1, 1'bz);
    en = 1'b1;
    #1 expect_outputs(1'b0, 1'b1);
    en = 1'bx;
    #1 expect_outputs(1'bx, 1'bx);
    if (pulled !== 4'b1101) begin
      $display("pulled was %b, expected 1101", pulled);
      failures++;
    end
  end

  final begin
    if (failures != 0) $fatal(1, "%0d checks failed", failures);
    $display("All checks passed");
  end
endmodule
