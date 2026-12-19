// A covergroup with a clocking event is sampled as the event occurs, as though
// the process making it occur had called its sample() method (LRM 19.3), and a
// value-change callback is called for the change it was placed on (LRM
// 38.36.1). A continuous assignment reading the changed object is a process of
// its own, evaluated once its operand has changed (LRM 4.9.1, 10.3.2), and the
// standard leaves open whether that comes before such a sample (LRM 4.7). Lyra
// runs the sample and the callback at the change, before any process the change
// woke, so each sees what the assignment drives as it was before the change,
// whatever drives its operand: a net, or a variable a continuous assignment
// drives. Two assignments of one variable are two such processes, and Lyra
// evaluates them in the order they are written, so a sample at the change of
// the first sees the second as it was; a callback on the first sees it so, and
// a write of the first from foreign code leaves the second alone.
`timescale 1ns / 1ns

module Top;
  import "DPI-C" context function int place();
  import "DPI-C" context function int seen();
  import "DPI-C" context function int seen_second();
  import "DPI-C" context function void deposit(input string name, input int value);

  logic a = 1'b0;
  wire s;
  logic t;
  assign s = a;
  assign t = s;

  covergroup on_the_rise @(posedge s);
    t_at_the_rise: coverpoint t {bins zero = {1'b0};}
  endgroup
  on_the_rise sampled = new;

  logic b = 1'b0;
  logic n;
  assign n = b;
  logic m;
  assign m = n;

  logic c = 1'b0;
  logic c1, c2;
  assign c1 = c;
  assign c2 = c;
  covergroup on_the_first @(posedge c1);
    second_at_the_rise: coverpoint c2 {bins zero = {1'b0};}
  endgroup
  on_the_first sampled_first = new;

  logic [7:0] d = 8'd0;
  logic [7:0] d1, d2;
  assign d1 = d;
  assign d2 = d;

  initial begin
    if (place() !== 0) $fatal(1, "placing the callback failed");
    #1 a = 1'b1;
    b = 1'b1;
    c = 1'b1;
    #1;
    if (c2 !== 1'b1) $fatal(1, "c2 is %b, expected 1", c2);
    if (sampled_first.second_at_the_rise.get_inst_coverage() != 100.0)
      $fatal(1, "c2 at the rise of c1 was sampled covering %0.1f%% of the bin of 0, expected 100%%",
             sampled_first.second_at_the_rise.get_inst_coverage());
    if (seen_second() !== 0)
      $fatal(1, "the callback on c1 read c2 as %0d, expected 0", seen_second());
    deposit("Top.d1", 5);
    if (d1 !== 8'd5 || d2 !== 8'd0)
      $fatal(1, "with d1 written from foreign code, d1 d2 are %0d %0d, expected 5 0", d1, d2);
    deposit("Top.d2", 6);
    if (d1 !== 8'd5 || d2 !== 8'd6)
      $fatal(1, "with d2 written from foreign code, d1 d2 are %0d %0d, expected 5 6", d1, d2);
    d = 8'd2;
    #1;
    if (d1 !== 8'd2 || d2 !== 8'd2)
      $fatal(1, "after d changed, d1 d2 are %0d %0d, expected 2 2", d1, d2);
    if (m !== 1'b1) $fatal(1, "m is %b, expected 1", m);
    if (seen() !== 0) $fatal(1, "the callback on n read m as %0d, expected 0", seen());
    if (t !== 1'b1) $fatal(1, "t is %b, expected 1", t);
    if (sampled.t_at_the_rise.get_inst_coverage() != 100.0)
      $fatal(1, "t at the rise of s was sampled covering %0.1f%% of the bin of 0, expected 100%%",
             sampled.t_at_the_rise.get_inst_coverage());
    $display("All checks passed");
  end
endmodule
