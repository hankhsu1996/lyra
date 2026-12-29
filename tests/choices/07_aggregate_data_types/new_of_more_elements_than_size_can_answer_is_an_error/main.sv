// @reports: error line=14 message="an array cannot be made to hold more than 2147483647 elements"
//
// `new[N]` makes an array of N elements (LRM 7.5.1), and `size()` answers how
// many it has as an `int` (LRM 7.5.2). The standard does not say what becomes
// of an N no `int` holds. Lyra ends the run with an error at the `new` rather
// than leave an array whose size it cannot answer.
module Top;
  byte made[];
  longint too_many = 64'h1_0000_0001;

  initial begin
    $display("Ready for the report");
    // Its low 32 bits alone would be a size of 1.
    made = new[too_many];
    $display("All checks passed");
  end
endmodule
