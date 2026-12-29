// @rejected:
//
// A type parameter can only be set to a data type (LRM 6.20.3), and the name of
// a system function is none, so a conforming tool rejects this program.
module Holder #(parameter type T = int) ();
  T held;
endmodule

module Top;
  Holder #($time) holder ();

  initial $display("the program the standard rejects ran");
endmodule
