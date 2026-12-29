// A port connection written once on an array of instances is distributed over
// the elements (LRM 23.3.3.5). When the connection's size and type match a
// single instance's port, the same connection is made to every element; when
// it is an unpacked array whose slowest varying dimensions match the instance
// array's dimensions, its elements are matched to the elements of the instance
// array left index to left index; when it is a packed array, each instance
// gets a part-select of it, the rightmost to the instance at the right-hand
// index. Either way what each element receives is the continuous assignment a
// scalar instance would get, in both directions, for an array of more than one
// dimension, for a connection that is itself a part of a wider value, and for
// one that is what an operator returns, which is split by position whatever
// range its operands were declared with.
module Adder(input var int a, output int b);
  always_comb b = a + 1;
endmodule

module Successor #(int W = 2) (input logic [W-1:0] a, output wire [W-1:0] b);
  assign b = a + 1'b1;
endmodule

module Top;
  int per_element_in [3];
  int per_element_out [3];
  Adder u [3] (.a(per_element_in), .b(per_element_out));

  int shared_in;
  int replicated_out [2];
  Adder r [2] (.a(shared_in), .b(replicated_out));

  int grid_in [2][2];
  int grid_out [2][2];
  Adder g [2][2] (.a(grid_in), .b(grid_out));

  // A part-select of a vector, split two bits to each instance.
  logic [11:0] packed_in;
  wire [11:0] packed_out;
  Successor #(2) p [1:0] (.a(packed_in[9:6]), .b(packed_out[9:6]));

  // A slice of an unpacked array, an element to each instance.
  logic [3:0] slice_in [8];
  wire [3:0] slice_out [8];
  Successor #(4) s [3:0] (.a(slice_in[2:5]), .b(slice_out[2:5]));

  // What an operator returns, split as a vector or as an unpacked array is.
  logic [15:8] high_a, high_b;
  bit [15:8] two_state_a, two_state_b;
  logic pick;
  wire [7:0] and_out, not_out, chosen_out, two_state_out;
  Successor #(4) op_and [1:0] (.a(high_a & high_b), .b(and_out));
  Successor #(4) op_not [1:0] (.a(~high_a), .b(not_out));
  Successor #(4) op_pick [1:0] (.a(pick ? high_a : high_b), .b(chosen_out));
  Successor #(4) op_two_state [1:0] (
      .a(pick ? two_state_a : two_state_b), .b(two_state_out));
  // The narrower operand is extended before the result is split (LRM 11.6.1).
  bit signed [2:0] narrow;
  bit signed [7:0] signed_byte;
  wire [7:0] widened_out, signed_out;
  Successor #(4) op_widened [1:0] (.a(~(pick & high_a)), .b(widened_out));
  Successor #(4) op_signed [1:0] (.a(narrow + signed_byte), .b(signed_out));
  int from_two [2:5];
  int from_zero [0:3];
  int chosen_array_out [4];
  Adder op_array [3:0] (.a(pick ? from_two : from_zero), .b(chosen_array_out));

  initial begin
    high_a = 8'ha5;
    high_b = 8'hff;
    two_state_a = 8'ha5;
    two_state_b = 8'h5a;
    pick = 1;
    narrow = -2;
    signed_byte = 8'sh15;
    for (int i = 2; i <= 5; i++) from_two[i] = i * 10;
    for (int i = 0; i <= 3; i++) from_zero[i] = i;
    packed_in = 12'b0010_0100_0000;
    for (int i = 0; i < 8; i++) slice_in[i] = 4'(i);
    for (int i = 0; i < 3; i++) per_element_in[i] = i * 10;
    shared_in = 7;
    for (int i = 0; i < 2; i++)
      for (int j = 0; j < 2; j++) grid_in[i][j] = (i * 2 + j) * 100;
  end

  final begin
    if (per_element_out[0] !== 1)
      $fatal(1, "per_element_out[0] was %0d, expected 1", per_element_out[0]);
    if (per_element_out[1] !== 11)
      $fatal(1, "per_element_out[1] was %0d, expected 11", per_element_out[1]);
    if (per_element_out[2] !== 21)
      $fatal(1, "per_element_out[2] was %0d, expected 21", per_element_out[2]);

    if (replicated_out[0] !== 8)
      $fatal(1, "replicated_out[0] was %0d, expected 8", replicated_out[0]);
    if (replicated_out[1] !== 8)
      $fatal(1, "replicated_out[1] was %0d, expected 8", replicated_out[1]);

    if (grid_out[0][0] !== 1)
      $fatal(1, "grid_out[0][0] was %0d, expected 1", grid_out[0][0]);
    if (grid_out[0][1] !== 101)
      $fatal(1, "grid_out[0][1] was %0d, expected 101", grid_out[0][1]);
    if (grid_out[1][0] !== 201)
      $fatal(1, "grid_out[1][0] was %0d, expected 201", grid_out[1][0]);
    if (grid_out[1][1] !== 301)
      $fatal(1, "grid_out[1][1] was %0d, expected 301", grid_out[1][1]);

    if (packed_out !== 12'bzz11_10zz_zzzz)
      $fatal(1, "packed_out was %b, expected zz1110zzzzzz", packed_out);
    for (int i = 0; i < 8; i++) begin
      logic [3:0] expected;
      expected = i >= 2 && i <= 5 ? 4'(i + 1) : 4'bzzzz;
      if (slice_out[i] !== expected)
        $fatal(1, "slice_out[%0d] was %b, expected %b", i, slice_out[i],
               expected);
    end

    if (and_out !== 8'hb6 || not_out !== 8'h6b)
      $fatal(1, "and_out and not_out were %h %h, expected b6 6b", and_out,
             not_out);
    if (chosen_out !== 8'hb6 || two_state_out !== 8'hb6)
      $fatal(1, "chosen_out and two_state_out were %h %h, expected b6 b6",
             chosen_out, two_state_out);
    if (widened_out !== 8'h0f || signed_out !== 8'h24)
      $fatal(1, "widened_out and signed_out were %h %h, expected 0f 24",
             widened_out, signed_out);
    for (int i = 0; i < 4; i++)
      if (chosen_array_out[i] !== (i + 2) * 10 + 1)
        $fatal(1, "chosen_array_out[%0d] was %0d, expected %0d", i,
               chosen_array_out[i], (i + 2) * 10 + 1);
    $display("All checks passed");
  end
endmodule
