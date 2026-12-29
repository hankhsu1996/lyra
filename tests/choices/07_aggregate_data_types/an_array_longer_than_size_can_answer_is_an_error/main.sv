// @reports: error line=16 message="an array cannot be made to hold more than 2147483647 elements"
//
// Unpacking through a `with` range past the end of a dynamic array resizes the
// array to hold the range (LRM 11.4.14.4), and `size()` answers how many
// elements it then has as an `int` (LRM 7.5.2). The standard does not say what
// becomes of a range so far out that no `int` holds that many. Lyra ends the
// run with an error at the statement rather than leave an array whose size it
// cannot answer.
module Top;
  byte grown[] = '{1, 2};
  logic [199:0] far = 200'h1 << 180;

  initial begin
    $display("Ready for the report");
    // The report is placed where the array would have grown.
    {>>{grown with [far]}} = 8'h07;
    $display("All checks passed");
  end
endmodule
