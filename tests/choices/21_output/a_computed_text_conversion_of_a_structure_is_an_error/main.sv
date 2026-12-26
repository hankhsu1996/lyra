// @reports: error
//
// An unpacked structure prints as its assignment pattern under %p (LRM
// 21.2.1.6) and as its members' binary data under %u and %z (LRM 21.2.1.1),
// and the other integer format specifications "shall not be used with any
// unpacked aggregate type". A format string the program computes meets its
// directive only as the call runs, where nothing checked it, so Lyra ends the
// run there with an error, as it does for any unpacked aggregate a computed
// directive asks another reading of.
module Top;
  typedef struct {
    bit [31:0] low;
    bit [31:0] high;
  } two_units;

  two_units t;
  string format;
  string text;

  initial begin
    t.low = 32'h41424344;
    t.high = 32'h45464748;
    format = "%u";
    text = $sformatf(format, t);
    if (text.len() != 8)
      $fatal(1, "a computed %%u wrote %0d characters, expected 8", text.len());
    format = "%d";
    $display("Ready for the report");
    text = $sformatf(format, t);
    $display("All checks passed");
  end
endmodule
