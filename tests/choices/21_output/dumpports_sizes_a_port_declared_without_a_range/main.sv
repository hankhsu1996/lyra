// The size of a port in an extended VCD file is "the number of bits in the
// port", its index range where it is a bus, and yet "If no vector_index is
// found, the port is considered scalar (1-bit wide)" (LRM 21.7.4.2). A type may
// be a vector without its declaration writing a range: an integer type with a
// predefined width matches a packed array with a single [n-1:0] dimension (LRM
// 7.4.1), the bits of a packed structure and of a packed union are numbered so
// too (LRM 7.2.1, 7.3.1), and an enumeration stating no base type is an int
// (LRM 6.19). Lyra writes that range, so an entry's size says how many
// characters its values have. A port of one bit and a real one have the size 1.
`timescale 1ns / 1ns
package types;
  typedef struct packed {logic [3:0] high; logic low;} pair_t;
  typedef union packed {logic [4:0] bits; pair_t pair;} either_t;
  typedef struct packed {logic only;} single_t;
  typedef enum {IDLE, BUSY} state_t;
endpackage

module Child
  import types::*;
(
    input byte b,
    input shortint s,
    input int i,
    input longint l,
    input integer g,
    input time t,
    input pair_t pair,
    input either_t either,
    input single_t single,
    input state_t state,
    input var real level
);
endmodule

module Top;
  import types::*;
  pair_t pair = 5'b10101;
  Child c (.b(8'd2), .s(16'd3), .i(1), .l(64'd4), .g(5), .t(6), .pair(pair),
           .either(pair), .single(1'b1), .state(BUSY), .level(2.5));

  initial begin
    $dumpports(c, "ports.evcd");
    #1 pair = 5'b01010;
    #1 $display("All checks passed");
  end
endmodule
