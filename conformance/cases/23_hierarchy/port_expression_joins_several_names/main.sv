// An explicit port in an ANSI header may join several names the module declares
// in a concatenation (LRM 23.2.2.2), the first written taking the most
// significant bits (LRM 11.4.12). What is joined may be a whole declaration, a
// select, a member of a structure or a concatenation of these. An input lands
// in each and leaves what it does not name alone, an output follows each, and
// an inout joins the nets on its two sides (LRM 23.3.3.7). The port has the
// type of the concatenation, which is unsigned whatever it joins. A module at
// the top of the design may have such a port, which nothing connects.
typedef struct packed {
  logic [1:0] tag;
  logic signed [3:0] level;
} Status;

module Variables(
  input .taken({whole, status.level, {array[1], vector[2:1]}}),
  output .given({flag, status, array[0]}),
  input .one({alone})
);
  logic [3:0] whole;
  Status status;
  logic [1:0] array[2];
  logic [3:0] vector;
  logic flag;
  logic signed [3:0] alone;
  int changes;

  initial begin
    status.tag = 2'b10;
    vector[3] = 1'b1;
    vector[0] = 1'b0;
    array[0] = 2'b01;
    flag = 1'b0;
  end
  always @(whole) changes++;
endmodule

module Nets(
  input .into({high, low}),
  output .out({low, high}),
  inout .both({left, right[2:1]})
);
  wire [1:0] high;
  wire [3:0] low;
  wire left;
  wire [3:0] right;

  assign left = 1'b1;
  assign right[0] = 1'b0;
endmodule

module Mixed(input .into({a_net, a_variable}));
  wire [3:0] a_net;
  logic [3:0] a_variable;
endmodule

module Top(input .unconnected({first, second}));
  logic [1:0] first;
  wire [1:0] second;

  logic [11:0] sent = 12'ha5c;
  logic [8:0] received;
  logic [31:0] widened;
  Variables variables(.taken(sent), .given(received), .one(4'b1111));
  Variables extended(.taken('0), .given(widened), .one('0));

  wire [5:0] onto = 6'b10_0110;
  wire [5:0] from;
  wire [2:0] shared;
  assign shared[1:0] = 2'b01;
  Nets nets(.into(onto), .out(from), .both(shared));

  wire [3:0] upper;
  wire [3:0] lower;
  assign upper = 4'h9;
  assign lower = 4'h6;
  Mixed mixed({upper, lower});

  wire [15:0] spread = 16'h1234;
  Mixed each[2](.into(spread));

  initial begin
    #1;
    if (variables.whole !== 4'ha)
      $fatal(1, "whole was %h, expected a", variables.whole);
    if (variables.status !== 6'b10_0101)
      $fatal(1, "status was %b, expected 100101", variables.status);
    if (variables.array[1] !== 2'b11 || variables.array[0] !== 2'b01)
      $fatal(1, "array was %b %b, expected 01 11", variables.array[0],
             variables.array[1]);
    if (variables.vector !== 4'b1000)
      $fatal(1, "vector was %b, expected 1000", variables.vector);
    if (variables.alone !== -4'sd1)
      $fatal(1, "alone was %0d, expected -1", variables.alone);
    if (received !== 9'b0_100101_01)
      $fatal(1, "received was %b, expected 010010101", received);
    if (widened !== 32'b0_100000_01)
      $fatal(1, "widened was %b, expected 10000001", widened);

    if (nets.high !== 2'b10 || nets.low !== 4'b0110)
      $fatal(1, "nets took %b %b, expected 10 0110", nets.high, nets.low);
    if (from !== 6'b0110_10) $fatal(1, "from was %b, expected 011010", from);
    if (shared !== 3'b101) $fatal(1, "shared was %b, expected 101", shared);
    if (nets.right !== 4'bz010)
      $fatal(1, "right was %b, expected z010", nets.right);

    if (mixed.a_net !== 4'h9 || mixed.a_variable !== 4'h6)
      $fatal(1, "mixed took %h %h, expected 9 6", mixed.a_net,
             mixed.a_variable);
    if (each[0].a_net !== 4'h1 || each[0].a_variable !== 4'h2 ||
        each[1].a_net !== 4'h3 || each[1].a_variable !== 4'h4)
      $fatal(1, "the array took %h%h %h%h, expected 12 34", each[0].a_net,
             each[0].a_variable, each[1].a_net, each[1].a_variable);
    if (first !== 2'bxx || second !== 2'bzz)
      $fatal(1, "the top's own port left %b %b, expected xx zz", first, second);

    sent = 12'h3a2;
    variables.flag = 1'b1;
    #1;
    if (variables.whole !== 4'h3 || variables.status !== 6'b10_1010 ||
        variables.array[1] !== 2'b00 || variables.vector !== 4'b1100)
      $fatal(1, "after the change %h %b %b %b", variables.whole,
             variables.status, variables.array[1], variables.vector);
    if (received !== 9'b1_101010_01)
      $fatal(1, "received changed to %b, expected 110101001", received);
    $display("All checks passed");
  end
endmodule
