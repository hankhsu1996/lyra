// The integer conversions may be used with any integral type and %e, %f and %g
// with real numbers (LRM 21.2.1.1, Table 21-2), and an argument given no format
// is written in the task's default radix; what either does with a value of the
// other numeric kind the standard does not say. Lyra converts the value as the
// language converts between the two kinds (LRM 6.12.1): an integral value to
// the nearest real, its unknown and high-impedance bits read as zero, and a
// real to the nearest integer, a tie rounded away from zero, held in 64 signed
// bits for a real and 32 for a shortreal. A real given no format is written as
// %f writes it, in every radix. The front end evaluates a constant call by the
// same rules, so a call writes one text whichever of the two evaluates it. This
// case holds Lyra to that.
module Top;
  int count;
  int negative_count;
  logic [7:0] unknown_bits;
  logic [99:0] wide;
  real tie;
  real negative_tie;
  real below_tie;
  real minus_one;
  real code;
  shortreal short_tie;
  realtime real_time;
  string format;
  string text;

  initial begin
    count = 12;
    negative_count = -3;
    unknown_bits = 8'b1x1z;
    wide = 100'd1 << 80;
    tie = 2.5;
    negative_tie = -2.5;
    below_tie = 2.4;
    minus_one = -1.0;
    code = 65.4;
    short_tie = 2.5;
    real_time = 1.5;

    if ($sformatf("%0.2f", count) != "12.00")
      $fatal(1, "%%0.2f of 12 was '%0.2f'", count);
    if ($sformatf("%e", count) != "1.200000e+01")
      $fatal(1, "%%e of 12 was '%e'", count);
    if ($sformatf("%g", count) != "12")
      $fatal(1, "%%g of 12 was '%g'", count);
    if ($sformatf("%.1f", negative_count) != "-3.0")
      $fatal(1, "%%.1f of -3 was '%.1f'", negative_count);
    if ($sformatf("%.1f", unknown_bits) != "10.0")
      $fatal(1, "%%.1f of 8'b1x1z was '%.1f'", unknown_bits);
    if ($sformatf("%0.2f", 12) != "12.00")
      $fatal(1, "%%0.2f of the literal 12 was '%0.2f'", 12);
    if ($sformatf("%e", wide) != "1.208926e+24")
      $fatal(1, "%%e of 2**80 was '%e'", wide);
    #5;
    if ($sformatf("%.1f", $time) != "5.0")
      $fatal(1, "%%.1f of $time was '%.1f'", $time);

    if ($sformatf("%0d", tie) != "3")
      $fatal(1, "%%0d of 2.5 was '%0d'", tie);
    if ($sformatf("%0d", negative_tie) != "-3")
      $fatal(1, "%%0d of -2.5 was '%0d'", negative_tie);
    if ($sformatf("%0d", below_tie) != "2")
      $fatal(1, "%%0d of 2.4 was '%0d'", below_tie);
    if ($sformatf("%h", tie) != "0000000000000003")
      $fatal(1, "%%h of 2.5 was '%h'", tie);
    if ($sformatf("%0x", tie) != "3")
      $fatal(1, "%%0x of 2.5 was '%0x'", tie);
    if ($sformatf("%0o", tie) != "3")
      $fatal(1, "%%0o of 2.5 was '%0o'", tie);
    if ($sformatf("%0b", tie) != "11")
      $fatal(1, "%%0b of 2.5 was '%0b'", tie);
    if ($sformatf("%h", minus_one) != "ffffffffffffffff")
      $fatal(1, "%%h of -1.0 was '%h'", minus_one);
    if ($sformatf("%c", code) != "A")
      $fatal(1, "%%c of 65.4 was '%c'", code);
    if ($sformatf("%h", short_tie) != "00000003")
      $fatal(1, "%%h of a shortreal 2.5 was '%h'", short_tie);
    if ($sformatf("%0d", real_time) != "2")
      $fatal(1, "%%0d of a realtime 1.5 was '%0d'", real_time);

    format = "%0.2f";
    text = $sformatf(format, count);
    if (text != "12.00")
      $fatal(1, "a computed %%0.2f of 12 was '%s'", text);
    format = "%.1f";
    text = $sformatf(format, unknown_bits);
    if (text != "10.0")
      $fatal(1, "a computed %%.1f of 8'b1x1z was '%s'", text);
    format = "%0d";
    text = $sformatf(format, negative_tie);
    if (text != "-3")
      $fatal(1, "a computed %%0d of -2.5 was '%s'", text);
    format = "%h";
    text = $sformatf(format, short_tie);
    if (text != "00000003")
      $fatal(1, "a computed %%h of a shortreal 2.5 was '%s'", text);

    $swrite(text, tie);
    if (text != "2.500000")
      $fatal(1, "2.5 written with no format was '%s'", text);
    $swriteh(text, tie);
    if (text != "2.500000")
      $fatal(1, "2.5 written in hexadecimal with no format was '%s'", text);
    $swriteb(text, short_tie);
    if (text != "2.500000")
      $fatal(1, "a shortreal 2.5 written in binary with no format was '%s'",
             text);
    $display("All checks passed");
  end
endmodule
