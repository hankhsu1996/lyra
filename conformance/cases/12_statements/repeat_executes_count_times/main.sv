// A repeat loop executes its statement a fixed number of times, given by its
// count expression, whether that expression is a literal or a variable and
// whether the statement is a block or a single assignment (LRM 12.7.2). The
// count is the number its value is: an unsigned value is never negative (LRM
// 9.4.5), however its top bit is set, and a value wider than any machine word
// counts every bit. A body that leaves the loop by `break` (LRM 12.8) shows a
// count too large to run out is not taken as a small one. A real count is
// rounded to an integer, as a real read as an integer is (LRM 6.12.1), and a
// real too large for any machine word counts as the number it is too.
module Top;
  int i;
  int sum;
  int x;
  int n;
  int k;
  int series;
  bit [7:0] small_unsigned;
  int small_unsigned_passes;
  bit [31:0] top_bit_set;
  int top_bit_set_passes;
  bit [63:0] all_ones;
  int all_ones_passes;
  bit [71:0] beyond_a_word;
  int beyond_a_word_passes;
  bit signed [71:0] signed_beyond_a_word;
  int signed_beyond_a_word_passes;
  real fraction;
  int fraction_passes;
  real large_real;
  int large_real_passes;

  initial begin
    i = 0;
    sum = 0;
    repeat (5) begin
      sum = sum + i;
      i = i + 1;
    end

    x = 0;
    repeat (4) x = x + 1;

    n = 6;
    k = 1;
    series = 0;
    repeat (n) begin
      series = series + k;
      k = k + 1;
    end

    small_unsigned = -3;
    small_unsigned_passes = 0;
    repeat (small_unsigned) small_unsigned_passes++;

    top_bit_set = 32'hFFFF_FFFF;
    top_bit_set_passes = 0;
    repeat (top_bit_set) begin
      top_bit_set_passes++;
      if (top_bit_set_passes == 5) break;
    end

    all_ones = '1;
    all_ones_passes = 0;
    repeat (all_ones) begin
      all_ones_passes++;
      if (all_ones_passes == 5) break;
    end

    beyond_a_word = {8'd1, 64'd2};
    beyond_a_word_passes = 0;
    repeat (beyond_a_word) begin
      beyond_a_word_passes++;
      if (beyond_a_word_passes == 5) break;
    end

    signed_beyond_a_word = {8'sd1, 64'd2};
    signed_beyond_a_word_passes = 0;
    repeat (signed_beyond_a_word) begin
      signed_beyond_a_word_passes++;
      if (signed_beyond_a_word_passes == 5) break;
    end

    fraction = 2.7;
    fraction_passes = 0;
    repeat (fraction) fraction_passes++;

    large_real = 1.0e19;
    large_real_passes = 0;
    repeat (large_real) begin
      large_real_passes++;
      if (large_real_passes == 5) break;
    end
  end

  final begin
    if (i !== 5) $fatal(1, "i was %0d, expected 5", i);
    if (sum !== 10) $fatal(1, "sum was %0d, expected 10", sum);
    if (x !== 4) $fatal(1, "x was %0d, expected 4", x);
    if (series !== 21) $fatal(1, "series was %0d, expected 21", series);
    if (small_unsigned_passes !== 253)
      $fatal(1, "an 8-bit unsigned -3 ran %0d times, expected 253",
             small_unsigned_passes);
    if (top_bit_set_passes !== 5)
      $fatal(1, "32'hFFFF_FFFF ran %0d times before the break, expected 5",
             top_bit_set_passes);
    if (all_ones_passes !== 5)
      $fatal(1, "64 one bits ran %0d times before the break, expected 5",
             all_ones_passes);
    if (beyond_a_word_passes !== 5)
      $fatal(1, "2**64 + 2 ran %0d times before the break, expected 5",
             beyond_a_word_passes);
    if (signed_beyond_a_word_passes !== 5)
      $fatal(1, "a signed 2**64 + 2 ran %0d times before the break, expected 5",
             signed_beyond_a_word_passes);
    if (fraction_passes !== 3)
      $fatal(1, "a count of 2.7 ran %0d times, expected 3", fraction_passes);
    if (large_real_passes !== 5)
      $fatal(1, "a real count of 1.0e19 ran %0d times before the break, expected 5",
             large_real_passes);
    $display("All checks passed");
  end
endmodule
