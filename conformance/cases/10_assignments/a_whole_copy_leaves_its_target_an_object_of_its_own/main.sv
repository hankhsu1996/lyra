// A continuous assignment of the whole of one object to another of its type
// computes nothing, but it is still an assignment between two objects (LRM
// 10.3, 23.3.3.2): the target follows the source, a procedure waiting on the
// target wakes when the source changes, and the target is a name of its own.
// This holds wherever the assignment comes from -- an explicit `assign`, an
// input port declared `var`, an input port whose port expression names a
// variable (LRM 23.2.2.1), an output port connected to a variable, and an
// assignment to a net with no other driver.
//
// A force of the target overrides it alone (LRM 10.6.2): the source keeps its
// value, an assignment reading the target follows the forced value, and an
// assignment reading the source does not. Releasing a variable reestablishes
// its assignment, and releasing a net gives it its driver's value again. A
// force of one bit of a net leaves its other bits following the source. A
// force of the source is a value of the source, which every target shows. Two
// assignments reading each other give each other nothing but their initial
// value.
module Child (
    input var logic [7:0] i
);
endmodule

module Expressed (
    .p(v)
);
  input var logic [7:0] v;
endmodule

module Driver (
    input var logic [7:0] i,
    output logic [7:0] o
);
  assign o = i;
endmodule

module Top;
  logic [7:0] a = 8'd1;
  logic [7:0] b;
  logic [7:0] c;
  logic [7:0] d;
  logic [7:0] y;
  wire [7:0] w;
  logic [7:0] ring_one;
  logic [7:0] ring_two;

  assign b = a;
  assign c = b;
  assign d = a;
  assign w = a;
  assign ring_one = ring_two;
  assign ring_two = ring_one;

  Child child (.i(a));
  Expressed expressed (.p(a));
  Driver driver (
      .i(a),
      .o(y)
  );

  int b_wakes = 0;
  int y_wakes = 0;
  int w_wakes = 0;
  int child_wakes = 0;
  always @(b) b_wakes++;
  always @(y) y_wakes++;
  always @(w) w_wakes++;
  always @(child.i) child_wakes++;

  task automatic expect_all(input logic [7:0] want, input string when);
    if (b !== want || c !== want || d !== want || y !== want || w !== want ||
        child.i !== want || expressed.v !== want || driver.o !== want)
      $fatal(1, "%s: b=%h c=%h d=%h y=%h w=%h child=%h expressed=%h driver=%h, expected %h",
             when, b, c, d, y, w, child.i, expressed.v, driver.o, want);
  endtask

  initial begin
    #1;
    expect_all(8'd1, "at the start");
    b_wakes = 0;
    y_wakes = 0;
    w_wakes = 0;
    child_wakes = 0;
    a = 8'd2;
    #1;
    expect_all(8'd2, "after the source changed");
    if (b_wakes !== 1 || y_wakes !== 1 || w_wakes !== 1 || child_wakes !== 1)
      $fatal(1, "waits on the targets woke %0d %0d %0d %0d times, expected once each",
             b_wakes, y_wakes, w_wakes, child_wakes);

    force b = 8'd9;
    #1;
    if (a !== 8'd2 || b !== 8'd9 || c !== 8'd9 || d !== 8'd2)
      $fatal(1, "a forced target: a=%h b=%h c=%h d=%h", a, b, c, d);
    a = 8'd3;
    #1;
    if (b !== 8'd9 || c !== 8'd9 || d !== 8'd3)
      $fatal(1, "the source moved a forced target: b=%h c=%h d=%h", b, c, d);
    release b;
    #1;
    expect_all(8'd3, "after the target's release");

    force b = 8'd4;
    force c = 8'd5;
    #1;
    release b;
    #1;
    if (b !== 8'd3 || c !== 8'd5)
      $fatal(1, "releasing b ended the force of c: b=%h c=%h", b, c);
    release c;
    #1;
    if (c !== 8'd3) $fatal(1, "a released c was %h, expected 3", c);

    force w[0] = 1'b0;
    a = 8'h11;
    #1;
    if (w !== 8'h10 || b !== 8'h11)
      $fatal(1, "a bit force of a net: w=%h b=%h", w, b);
    release w[0];
    #1;
    expect_all(8'h11, "after a bit's release");

    force y = 8'd6;
    force child.i = 8'd7;
    force expressed.v = 8'd8;
    force w = 8'd9;
    #1;
    if (a !== 8'h11 || driver.o !== 8'h11 || driver.i !== 8'h11)
      $fatal(1, "forcing the targets moved a=%h driver.i=%h driver.o=%h", a,
             driver.i, driver.o);
    if (y !== 8'd6 || child.i !== 8'd7 || expressed.v !== 8'd8 || w !== 8'd9)
      $fatal(1, "forced targets: y=%h child=%h expressed=%h w=%h", y, child.i,
             expressed.v, w);
    a = 8'h12;
    #1;
    if (y !== 8'd6 || child.i !== 8'd7 || expressed.v !== 8'd8 || w !== 8'd9)
      $fatal(1, "the source moved forced targets: y=%h child=%h expressed=%h w=%h",
             y, child.i, expressed.v, w);
    release y;
    release child.i;
    release expressed.v;
    release w;
    #1;
    expect_all(8'h12, "after the targets' release");

    force a = 8'h20;
    #1;
    expect_all(8'h20, "while the source is forced");
    release a;
    a = 8'h21;
    #1;
    expect_all(8'h21, "after the source's release");

    if (ring_one !== 8'bx || ring_two !== 8'bx)
      $fatal(1, "two assignments reading each other gave %h and %h", ring_one,
             ring_two);

    $display("All checks passed");
  end
endmodule
