// @reports: error
//
// The string conversion reads its argument as a sequence of 8-bit codes (LRM
// 21.2.1.7), which a real does not hold, and the language converts a real to
// no string (LRM 6.16). A format string the program computes meets its
// directive only as the call runs, where nothing checked it, so Lyra ends the
// run there with an error, as it does for a value a computed directive asks a
// reading of that its type does not have.
module Top;
  real value;
  string format;
  string text;

  initial begin
    value = 2.5;
    format = "%0.1f";
    text = $sformatf(format, value);
    if (text != "2.5")
      $fatal(1, "a computed %%0.1f gave '%s', expected '2.5'", text);
    format = "%s";
    $display("Ready for the report");
    text = $sformatf(format, value);
    $display("All checks passed");
  end
endmodule
