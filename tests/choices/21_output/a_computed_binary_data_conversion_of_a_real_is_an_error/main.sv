// @reports: error
//
// %u and %z write "the binary representation of the specified data" (LRM
// 21.2.1.1), defined for a packed value, an unpacked structure and an unpacked
// union, and a real is none of them. The front end refuses a real under either
// in a format string it can read, and a format string the program computes
// meets its directive only as the call runs, so Lyra ends the run there with
// an error, as it does for a real under %s.
module Top;
  real r;
  string format;
  string text;

  initial begin
    r = 2.0;
    format = "%0d";
    text = $sformatf(format, r);
    if (text != "2")
      $fatal(1, "a computed %%0d of a real wrote '%s', expected '2'", text);
    format = "%u";
    $display("Ready for the report");
    text = $sformatf(format, r);
    $display("All checks passed");
  end
endmodule
