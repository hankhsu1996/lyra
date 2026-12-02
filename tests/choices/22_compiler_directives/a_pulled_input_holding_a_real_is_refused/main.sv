// @rejected:
//
// An input an instance leaves unconnected under `unconnected_drive is pulled
// instead of taking the normal default (LRM 22.9), and a pull places a logic
// value on bits (LRM 28.10). A real has no bits the value is placed on, and
// the normal default is the one the directive says is not used, so the
// standard gives the input no value and Lyra refuses the instance that leaves
// it unconnected. An input whose every position is a bit is pulled bit by bit.
`unconnected_drive pull1
module Leaf (input var real r);
endmodule
`nounconnected_drive

module Top;
  Leaf leaf ();

  initial #1 $display("the program the standard leaves unsettled ran");
endmodule
