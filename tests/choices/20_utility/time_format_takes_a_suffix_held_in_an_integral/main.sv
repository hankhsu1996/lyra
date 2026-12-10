// $timeformat's third argument is the suffix every %t writes after the time
// (LRM 20.4.3), which the standard calls a string without saying whether an
// integral value containing one is that string, as it says of the name $fopen
// opens (LRM 21.3.1). The front end accepts one, and Lyra reads it as the
// string the value holds, its characters without the zero bytes ahead of them
// (LRM 6.16). This case holds Lyra to that.
`timescale 1ns / 1ps
module Top;
  reg [8*8:1] suffix;
  string formatted;

  initial begin
    suffix = " ns";
    formatted = "unformatted";
    #5;
    $timeformat(-9, 1, suffix, 0);
    formatted = $sformatf("%t", $time);
    if (formatted != "5.0 ns")
      $fatal(1, "formatted was '%s', expected '5.0 ns'", formatted);
    $display("All checks passed");
  end
endmodule
