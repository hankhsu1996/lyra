// @rejected:
//
// $timeformat takes its units, precision, suffix and minimum field width
// together or none of them: its one optional group holds all four (LRM Syntax
// 20-5), so a conforming tool rejects a call giving two.
module Top;
  initial begin
    $timeformat(-9, 2);
    $display("the program the standard rejects ran at %t", $realtime);
  end
endmodule
