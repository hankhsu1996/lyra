// A continuous assignment updates its target whenever an operand changes
// (LRM 10.3), however wide the operand and whichever of its bits change: a
// chain of them, each driving a variable (LRM 10.3.2), carries a change in
// only the lowest or only the highest bit, of a value of one word, of two and
// of many, to its end, and a procedure waiting on the end wakes once for each.
// Whether it also wakes for the first value the chain drives at time zero
// depends on whether it was waiting yet (LRM 4.7), so only its wakes after
// time zero are counted.
module Top;
  logic [31:0] a32 = 0;
  logic [31:0] b32, c32;
  assign b32 = a32;
  assign c32 = b32;

  logic [127:0] a128 = 0;
  logic [127:0] b128, c128;
  assign b128 = a128;
  assign c128 = b128;

  logic [4095:0] a4096 = 0;
  logic [4095:0] b4096, c4096;
  assign b4096 = a4096;
  assign c4096 = b4096;

  int woken32;
  int woken128;
  int woken4096;
  always @(c32) if ($time > 0) woken32++;
  always @(c128) if ($time > 0) woken128++;
  always @(c4096) if ($time > 0) woken4096++;

  initial begin
    #1;
    a32[31] = 1;
    a128[127] = 1;
    a4096[4095] = 1;
    #1;
    if (c32 !== 32'h8000_0000)
      $fatal(1, "c32 was %h after its top bit", c32);
    if (c128 !== {1'b1, 127'b0})
      $fatal(1, "c128 was %h after its top bit", c128);
    if (c4096 !== {1'b1, 4095'b0})
      $fatal(1, "c4096 did not take its top bit");
    a32[0] = 1;
    a128[0] = 1;
    a4096[0] = 1;
    #1;
    if (c32 !== 32'h8000_0001)
      $fatal(1, "c32 was %h after its low bit", c32);
    if (c128 !== {1'b1, 126'b0, 1'b1})
      $fatal(1, "c128 was %h after its low bit", c128);
    if (c4096 !== {1'b1, 4094'b0, 1'b1})
      $fatal(1, "c4096 did not take its low bit");
  end

  final begin
    if (woken32 !== 2)
      $fatal(1, "c32's waiter woke %0d times, expected 2", woken32);
    if (woken128 !== 2)
      $fatal(1, "c128's waiter woke %0d times, expected 2", woken128);
    if (woken4096 !== 2)
      $fatal(1, "c4096's waiter woke %0d times, expected 2", woken4096);
    $display("All checks passed");
  end
endmodule
