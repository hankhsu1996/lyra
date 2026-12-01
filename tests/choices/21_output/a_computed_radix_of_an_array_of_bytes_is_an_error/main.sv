// @reports: error
//
// An unpacked array of bytes prints as its characters under %s (LRM 21.2.1.7)
// and as its assignment pattern under %p (LRM 21.2.1.6), and the integer
// format specifications "shall not be used with any unpacked aggregate type"
// (LRM 21.2.1.1). A format string the program computes meets its directive
// only as the call runs, where nothing checked it, so Lyra ends the run there
// with an error, as it does for any aggregate a computed directive asks
// another reading of.
module Top;
  byte bytes[0:1];
  string format;
  string text;

  initial begin
    bytes = '{"o", "k"};
    format = "%s";
    text = $sformatf(format, bytes);
    if (text != "ok")
      $fatal(1, "a computed %%s gave '%s', expected 'ok'", text);
    format = "%d";
    $display("Ready for the report");
    text = $sformatf(format, bytes);
    $display("All checks passed");
  end
endmodule
