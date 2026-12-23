// A covergroup with a clocking event is sampled as the event occurs, as though
// the process making it occur had called its sample() method (LRM 19.3), and a
// value-change callback is called for the change it was placed on (LRM
// 38.36.1). A continuous assignment reading the changed object is a process of
// its own, evaluated once its operand has changed (LRM 4.9.1, 10.3.2), and the
// standard leaves open whether that comes before such a sample (LRM 4.7). Lyra
// runs the sample and the callback at the change, before any process the change
// woke, so each sees what the assignment drives as it was before the change,
// whatever drives its operand: a net, a variable a continuous assignment
// drives, or a variable a procedure writes. Two assignments of one variable
// are two such processes. Lyra evaluates first those whose target something
// acts on -- a sample or a callback watching it, another assignment driving it
// -- in the order they are written where that is so from the start and in the
// order it came to be so otherwise, and then every other. So a sample at the
// change of the first sees the second as it was, and a sample at the change of
// the second sees the first as it is after where another assignment drives the
// first too, and as it was where nothing acts on it, whether or not the
// procedure's write is the last before it stops. A callback on the first sees
// the second as it was, and a write of the first from foreign code leaves the
// second alone.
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

  // The second target a net another assignment drives too; written with more
  // of the execution after it.
  logic f = 1'b0, f_other = 1'b0;
  logic f1;
  wire f2;
  assign f1 = f;
  assign f2 = f;
  assign f2 = f_other;
  covergroup on_the_first_beside_a_net @(posedge f1);
    net_at_the_rise: coverpoint (f2 === 1'b0) {bins unchanged = {1'b1};}
  endgroup
  on_the_first_beside_a_net sampled_beside_a_net = new;

  // The sample on the second, the first a net another assignment drives too;
  // written last before its procedure ends.
  logic g = 1'b0, g_other = 1'b0;
  wire g1;
  logic g2;
  assign g1 = g;
  assign g1 = g_other;
  assign g2 = g;
  covergroup on_the_second @(posedge g2);
    first_at_the_rise: coverpoint (g1 === 1'bx) {bins changed = {1'b1};}
  endgroup
  on_the_second sampled_second = new;
  initial #1 g = 1'b1;

  // The sample on the second, the first a net nothing acts on.
  logic h = 1'b0;
  wire h1;
  logic h2;
  assign h1 = h;
  assign h2 = h;
  covergroup on_the_second_beside_a_plain_net @(posedge h2);
    first_at_the_rise: coverpoint h1 {bins zero = {1'b0};}
  endgroup
  on_the_second_beside_a_plain_net sampled_beside_a_plain_net = new;

  logic [7:0] d = 8'd0;
  logic [7:0] d1, d2;
  assign d1 = d;
  assign d2 = d;

  logic e = 1'b0;
  logic e1;
  assign e1 = e;
  covergroup on_the_write @(posedge e);
    e1_at_the_rise: coverpoint e1 {bins zero = {1'b0};}
  endgroup
  on_the_write sampled_write = new;

  initial begin
    if (place() !== 0) $fatal(1, "placing the callback failed");
    #1 a = 1'b1;
    b = 1'b1;
    c = 1'b1;
    f = 1'b1;
    e = 1'b1;
    h = 1'b1;
    #1;
    if (h1 !== 1'b1) $fatal(1, "h1 is %b, expected 1", h1);
    if (sampled_beside_a_plain_net.first_at_the_rise.get_inst_coverage() != 100.0)
      $fatal(1, "h1 at the rise of h2 was not sampled at 0");
    if (sampled_beside_a_net.net_at_the_rise.get_inst_coverage() != 100.0)
      $fatal(1, "f2 at the rise of f1 was not sampled at 0");
    if (sampled_second.first_at_the_rise.get_inst_coverage() != 100.0)
      $fatal(1, "g1 at the rise of g2 was not sampled at x");
    if (c2 !== 1'b1) $fatal(1, "c2 is %b, expected 1", c2);
    if (e1 !== 1'b1) $fatal(1, "e1 is %b, expected 1", e1);
    if (sampled_write.e1_at_the_rise.get_inst_coverage() != 100.0)
      $fatal(1, "e1 at the rise of e was sampled covering %0.1f%% of the bin of 0, expected 100%%",
             sampled_write.e1_at_the_rise.get_inst_coverage());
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
