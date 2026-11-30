// A repeat loop whose count evaluates to zero executes its statement no
// times, because the count decides the number of passes before the first one
// rather than after it (LRM 12.7.2). A target the body would have advanced is
// therefore left holding what it held before the loop. A count that is
// negative, or that holds an unknown or a high-impedance bit anywhere, is
// treated as zero (LRM 12.7.2), however wide it is, and so is a negative real
// however large its magnitude.
module Top;
  int after_literal_zero;
  int n;
  int after_variable_zero;
  int negative;
  int after_negative;
  logic signed [71:0] wide_negative;
  int after_wide_negative;
  logic [3:0] one_unknown;
  int after_one_unknown;
  logic [3:0] one_high_impedance;
  int after_one_high_impedance;
  logic [71:0] wide_with_unknown;
  int after_wide_with_unknown;
  real large_negative_real;
  int after_large_negative_real;

  initial begin
    after_literal_zero = 5;
    repeat (0) after_literal_zero = after_literal_zero + 1;

    n = 0;
    after_variable_zero = 9;
    repeat (n) after_variable_zero = after_variable_zero + 1;

    negative = -3;
    after_negative = 0;
    repeat (negative) after_negative = after_negative + 1;

    // -(2**64 - 5): its low 64 bits read 5.
    wide_negative = -72'sd18446744073709551611;
    after_wide_negative = 0;
    repeat (wide_negative) after_wide_negative = after_wide_negative + 1;

    one_unknown = 4'b1x01;
    after_one_unknown = 0;
    repeat (one_unknown) after_one_unknown = after_one_unknown + 1;

    one_high_impedance = 4'b10z1;
    after_one_high_impedance = 0;
    repeat (one_high_impedance)
      after_one_high_impedance = after_one_high_impedance + 1;

    wide_with_unknown = {1'bx, 71'd2};
    after_wide_with_unknown = 0;
    repeat (wide_with_unknown)
      after_wide_with_unknown = after_wide_with_unknown + 1;

    large_negative_real = -1.0e19;
    after_large_negative_real = 0;
    repeat (large_negative_real) begin
      after_large_negative_real = after_large_negative_real + 1;
      if (after_large_negative_real == 5) break;
    end
  end

  final begin
    if (after_literal_zero !== 5)
      $fatal(1, "after_literal_zero was %0d, expected 5", after_literal_zero);
    if (after_variable_zero !== 9)
      $fatal(1, "after_variable_zero was %0d, expected 9",
             after_variable_zero);
    if (after_negative !== 0)
      $fatal(1, "a count of -3 ran %0d times, expected none", after_negative);
    if (after_wide_negative !== 0)
      $fatal(1, "a 72-bit count of -(2**64 - 5) ran %0d times, expected none",
             after_wide_negative);
    if (after_one_unknown !== 0)
      $fatal(1, "a count holding one unknown bit ran %0d times, expected none",
             after_one_unknown);
    if (after_one_high_impedance !== 0)
      $fatal(1,
             "a count holding one high-impedance bit ran %0d times, expected none",
             after_one_high_impedance);
    if (after_wide_with_unknown !== 0)
      $fatal(1,
             "a 72-bit count with an unknown top bit ran %0d times, expected none",
             after_wide_with_unknown);
    if (after_large_negative_real !== 0)
      $fatal(1, "a real count of -1.0e19 ran %0d times, expected none",
             after_large_negative_real);
    $display("All checks passed");
  end
endmodule
