// Between the caller and an imported subroutine stands a temporary of the
// formal's type: an input or inout actual is assigned to it at the call, and it
// is assigned to an output or inout actual at the return, each with the
// conversions of an assignment (LRM 35.6.1, 10.7, 6.12.1). So an actual of any
// type assignment allows may be given, and an output lands wherever an
// assignment may write -- an element, a part-select, a concatenation (LRM
// 13.5). A random variable is passed as a variable of its type (LRM Annex
// H.7.4): the foreign side sees no qualifier, and the call leaves its
// `rand_mode` alone.
module Top;
  typedef struct {
    rand int a;
    int b;
  } random_pair_t;

  class Holder;
    rand int a;
    randc bit [3:0] c;
    rand logic [39:0] w;
  endclass

  import "DPI-C" function int same_byte(input byte v);
  import "DPI-C" function int same_int(input int v);
  import "DPI-C" function real same_real(input real v);
  import "DPI-C" function longint same_wide(input logic [39:0] v);
  import "DPI-C" function int holds_words(
      input bit [69:0] v, input int w0, input int w1, input int w2);
  import "DPI-C" function void give_int(output int o, input int v);
  import "DPI-C" function void give_four_states(output logic [3:0] o);
  import "DPI-C" function void give_16_bits(output bit [15:0] o);
  import "DPI-C" function void give_4_bits(output bit [3:0] o);
  import "DPI-C" function void double_int(inout int io, output int seen);
  import "DPI-C" function void clear_byte(inout byte io, output byte seen);
  import "DPI-C" function void swap_pair(
      input random_pair_t i, output random_pair_t o);

  byte signed_byte = -5;
  byte unsigned unsigned_byte = 251;
  logic [7:0] four_state = 8'b1x0z_0101;
  logic [99:0] hundred_bits;
  int minus_one = -1;
  int i, seen;
  real r;
  logic [63:0] wide;
  longint long_value;
  int elements[0:3];
  int dynamic_elements[];
  int queue[$];
  bit [7:0] high, low, part;
  Holder h;
  random_pair_t pair, swapped;

  function automatic void check(string what, longint got, longint want);
    if (got !== want) $fatal(1, "%s was %0d, expected %0d", what, got, want);
  endfunction

  initial begin
    i = 300;
    check("a byte from 300", same_byte(i), 44);
    check("a byte from 16 bits", same_byte(16'h00FF), -1);
    check("an int from a byte", same_int(signed_byte), -5);
    check("an int from a byte unsigned", same_int(unsigned_byte), 251);
    check("an int from unknown bits", same_int(four_state), 133);
    r = 2.5;
    check("an int from 2.5", same_int(r), 3);
    r = -2.5;
    check("an int from -2.5", same_int(r), -3);
    i = 7;
    r = same_real(i);
    if (r != 7.0) $fatal(1, "a real from 7 was %f", r);
    check("70 bits from a signed value",
          holds_words(minus_one, 32'hFFFF_FFFF, 32'hFFFF_FFFF, 32'h3F), 1);
    check("70 bits from an unsigned value",
          holds_words(8'hF0, 32'hF0, 0, 0), 1);
    hundred_bits = {30'h3FFF_FFFF, 6'h05, 32'h1234_5678, 32'h9ABC_DEF0};
    check("70 bits from 100",
          holds_words(hundred_bits, 32'h9ABC_DEF0, 32'h1234_5678, 32'h05), 1);

    give_int(signed_byte, 32'h1234_5678);
    check("an int given to a byte", signed_byte, 120);
    give_int(r, 305419896);
    if (r != 305419896.0) $fatal(1, "an int given to a real was %f", r);
    give_int(wide, -2);
    check("an int given to 64 bits", wide, 64'hFFFF_FFFF_FFFF_FFFE);
    give_four_states(i);
    check("unknown bits given to an int", i, 4);
    give_int(elements[2], 21);
    check("an array element", elements[2], 21);
    dynamic_elements = new[2];
    give_int(dynamic_elements[1], 22);
    check("a dynamic array's element", dynamic_elements[1], 22);
    queue = '{0, 0};
    give_int(queue[0], 23);
    check("a queue's element", queue[0], 23);
    give_16_bits({high, low});
    check("the first of a concatenation", high, 8'hBE);
    check("the second of a concatenation", low, 8'hEF);
    give_4_bits(part[6:3]);
    check("a part-select", part, 8'h48);

    r = 2.75;
    double_int(r, seen);
    check("the int a real arrived as", seen, 3);
    if (r != 6.0) $fatal(1, "a real inout was %f, expected 6.0", r);
    long_value = 257;
    clear_byte(long_value, seen);
    check("the byte a longint arrived as", seen, 1);
    check("a longint inout", long_value, -1);

    h = new;
    h.a = -77;
    h.w = 40'h12_3456_789A;
    h.c = 4'd9;
    check("a rand member", same_int(h.a), -77);
    check("a randc member", same_int(h.c), 9);
    check("a wide rand member", same_wide(h.w), 64'h12_3456_789A);
    h.a.rand_mode(0);
    give_int(h.a, 1234);
    check("a rand member given a value", h.a, 1234);
    check("its rand_mode", h.a.rand_mode(), 0);
    check("another's rand_mode", h.w.rand_mode(), 1);
    if (h.randomize() !== 1) $fatal(1, "the randomization failed");
    check("the member held through a randomization", h.a, 1234);
    pair.a = 31;
    pair.b = 32;
    swap_pair(pair, swapped);
    check("the rand member of a structure", swapped.a, 32);
    check("the member beside it", swapped.b, 31);
    $display("All checks passed");
  end
endmodule
