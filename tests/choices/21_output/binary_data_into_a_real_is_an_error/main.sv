// @reports: error
//
// %u and %z read as many 32-bit units as the variable's width needs (LRM
// 21.3.4.3, 21.2.1.1), so the variable says how much they read. A real has no
// such width, and the clause lets the integer conversions read only into
// integral variables, so Lyra ends the run with an error where the call that
// meets the pair is written, as it does for a field width on a binary
// conversion and for one whose result is suppressed, which say nothing of how
// much to read either.
module Top;
  bit [31:0] number;
  real rate;
  string format;
  int matched;

  initial begin
    format = "%u";
    matched = $sscanf("ABCD", format, number);
    if (matched !== 1 || number !== 32'h4443_4241)
      $fatal(1, "%%u returned %0d and read %h", matched, number);
    $display("Ready for the report");
    matched = $sscanf("ABCDEFGH", format, rate);
    $display("All checks passed");
  end
endmodule
