// @reports: error
//
// A format string the program computes meets its directives only as the call
// runs (LRM 21.3.3), so an operand that is a tagged union holding another
// member than its first still prints under %p (LRM 21.2.1.6), and only %z,
// which writes the union as its first member (LRM 21.2.1.1), reads a member
// the tag does not name. Lyra ends the run there with the error that read
// raises (LRM 11.9).
module Top;
  typedef union tagged {
    bit [31:0] first;
    bit [63:0] second;
  } choice;

  choice c;
  string format;
  string text;

  initial begin
    c = tagged second 64'h1;
    format = "%p";
    text = $sformatf(format, c);
    if (text != "'{second:1}")
      $fatal(1, "a computed %%p wrote %s", text);
    format = "%z";
    $display("Ready for the report");
    text = $sformatf(format, c);
    $display("All checks passed");
  end
endmodule
