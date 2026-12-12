// @reports: error
//
// A scan stores what a conversion read as the language converts that kind of
// value to the output's type (LRM 21.3.4.3). A number read from text has no
// width, and the language casts an integral value to a string only at a width
// (LRM 6.16), so no rule says which characters it would be. Which conversion
// meets which output is the format's, which the program may compute, so Lyra
// ends the run with an error where the call that meets the pair is written,
// as `$value$plusargs` does (LRM 21.6).
module Top;
  string text;
  string format;
  int matched;

  initial begin
    matched = $sscanf("word", "%s", text);
    if (matched !== 1 || text != "word")
      $fatal(1, "%%s into a string returned %0d and read '%s'", matched, text);
    format = "%d";
    $display("Ready for the report");
    matched = $sscanf("12", format, text);
    $display("All checks passed");
  end
endmodule
