// A part-select whose position and width a parameter gives (LRM 11.5.1) is
// followed at that position: a continuous assignment, always_comb, always @*,
// an event control and a wait that read only that part each act when it changes
// (LRM 9.2.2.2.1, 9.4.2, 9.4.2.2, 9.4.3, 10.3.2). A continuous assignment does
// so too where the part counts up from its base, is given by two bounds, is a
// bit, is an element of an array or lies in a member of one, where the vector's
// indices ascend or go below zero, and whether a blocking write, a nonblocking
// write or a driver changed it.
typedef struct packed {
  logic [3:0] a;
  logic [7:0] b;
} pair_t;

module Reader #(
    parameter W = 4
) (
    input [2*W-1:0] s,
    input pair_t [W-1:0] pairs,
    input [7:0] bytes[W],
    input start
);
  wire [W-1:0] down = s[2*W-1-:W];
  wire [W-1:0] up = s[W+:W];
  wire [W-1:0] below = s[W-3+:W];
  wire [W-1:0] fixed = s[2*W-1:W];
  wire one = s[2*W-3];
  wire [7:0] element = bytes[W-1];
  wire [1:0] nested = pairs[W-1].b[W-1-:2];

  wire [0:2*W-1] ascending = s;
  wire [W-1:-W] around_zero = s;
  wire [W-1:0] of_ascending = ascending[W-2+:W];
  wire [W-1:0] of_around_zero = around_zero[-W+:W];

  logic [W-1:0] comb, star, waited;
  int events = 0;
  always_comb comb = s[2*W-1-:W];
  always @* star = s[2*W-1-:W];
  always @(s[2*W-1-:W]) events++;
  initial begin
    waited = 'x;
    wait (s[2*W-1-:W]);
    waited = s[2*W-1-:W];
  end

  logic [2*W-1:0] blocking = 0, nonblocking = 0;
  wire [2*W-1:0] driven;
  assign driven[2*W-1-:W] = s[W-1:0];
  assign driven[W-1:0] = '0;
  wire [W-1:0] of_blocking = blocking[2*W-1-:W];
  wire [W-1:0] of_nonblocking = nonblocking[2*W-1-:W];
  wire [W-1:0] of_driven = driven[2*W-1-:W];
  always @(posedge start) begin
    blocking[2*W-1-:W] = '1;
    nonblocking[2*W-1-:W] <= '1;
  end
endmodule

module Top;
  logic [7:0] s4 = 0;
  logic [9:0] s5 = 0;
  pair_t [3:0] pairs4 = 0;
  pair_t [4:0] pairs5 = 0;
  logic [7:0] bytes4[4] = '{default: 0};
  logic [7:0] bytes5[5] = '{default: 0};
  logic start = 0;

  Reader r4 (.s(s4), .pairs(pairs4), .bytes(bytes4), .start);
  Reader #(.W(5)) r5 (.s(s5), .pairs(pairs5), .bytes(bytes5), .start);

  initial begin
    #1;
    r4.events = 0;
    r5.events = 0;
    #1;
    s4 = 8'b0110_0011;
    s5 = 10'b10100_00110;
    pairs4[3].b = 8'b0000_1000;
    pairs5[4].b = 8'b0000_1000;
    bytes4[3] = 9;
    bytes5[4] = 7;
    start = 1;
    #1;
    if (r4.down !== 4'b0110 || r5.down !== 5'b10100)
      $fatal(1, "counting down read %b and %b", r4.down, r5.down);
    if (r4.up !== 4'b0110 || r5.up !== 5'b10100)
      $fatal(1, "counting up read %b and %b", r4.up, r5.up);
    if (r4.below !== 4'b0001 || r5.below !== 5'b00001)
      $fatal(1, "counting up from below read %b and %b", r4.below, r5.below);
    if (r4.fixed !== 4'b0110 || r5.fixed !== 5'b10100)
      $fatal(1, "two bounds read %b and %b", r4.fixed, r5.fixed);
    if (r4.one !== 1 || r5.one !== 1) $fatal(1, "a bit read %b and %b", r4.one, r5.one);
    if (r4.element !== 9 || r5.element !== 7)
      $fatal(1, "an element read %0d and %0d", r4.element, r5.element);
    if (r4.nested !== 2'b10 || r5.nested !== 2'b01)
      $fatal(1, "bits of a member read %b and %b", r4.nested, r5.nested);
    if (r4.of_ascending !== 4'b1000 || r5.of_ascending !== 5'b00001)
      $fatal(1, "ascending indices read %b and %b", r4.of_ascending, r5.of_ascending);
    if (r4.of_around_zero !== 4'b0011 || r5.of_around_zero !== 5'b00110)
      $fatal(1, "indices below zero read %b and %b", r4.of_around_zero, r5.of_around_zero);
    if (r4.comb !== 4'b0110 || r5.comb !== 5'b10100)
      $fatal(1, "always_comb read %b and %b", r4.comb, r5.comb);
    if (r4.star !== 4'b0110 || r5.star !== 5'b10100)
      $fatal(1, "always @* read %b and %b", r4.star, r5.star);
    if (r4.events !== 1 || r5.events !== 1)
      $fatal(1, "an event control saw %0d and %0d changes", r4.events, r5.events);
    if (r4.waited !== 4'b0110 || r5.waited !== 5'b10100)
      $fatal(1, "a wait ended with %b and %b", r4.waited, r5.waited);
    if (r4.of_blocking !== '1 || r5.of_blocking !== '1)
      $fatal(1, "a blocking write left %b and %b", r4.of_blocking, r5.of_blocking);
    if (r4.of_nonblocking !== '1 || r5.of_nonblocking !== '1)
      $fatal(1, "a nonblocking write left %b and %b", r4.of_nonblocking, r5.of_nonblocking);
    if (r4.of_driven !== 4'b0011 || r5.of_driven !== 5'b00110)
      $fatal(1, "a drive left %b and %b", r4.of_driven, r5.of_driven);

    s4[3:0] = 4'b1111;
    s5[4:0] = 5'b11111;
    #1;
    if (r4.events !== 1 || r5.events !== 1)
      $fatal(1, "a change outside the part was seen, %0d and %0d", r4.events, r5.events);
    $display("All checks passed");
  end
endmodule
