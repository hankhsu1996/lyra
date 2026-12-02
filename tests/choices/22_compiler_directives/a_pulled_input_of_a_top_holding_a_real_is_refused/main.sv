// @rejected:
//
// Nothing instantiates a top, so each of its inputs is unconnected (LRM
// 23.3.1), and under `unconnected_drive each is pulled instead of taking the
// normal default (LRM 22.9). A pull places a logic value on bits (LRM 28.10),
// which a structure holding a real does not have throughout, so the standard
// gives the input no value and Lyra refuses the top.
typedef struct {
  logic flag;
  real level;
} reading_t;

`unconnected_drive pull0
module Top (input var reading_t sample);
  initial #1 $display("the program the standard leaves unsettled ran");
endmodule
`nounconnected_drive
