// A final procedure runs once simulation time has ended, and no scheduled
// event executes after the final procedures have (LRM 9.2.3). A continuous
// assignment reaches its target by an active update event (LRM 4.9.1), so
// a write a final procedure makes reaches no continuous target, whether the
// assignment copies its source whole or computes from it, and whether it is
// written as an assignment or implied by a port connection (LRM 4.9.6).
module Sink (input var logic [3:0] v, input wire [3:0] w);
endmodule

module Top;
  logic [3:0] a = 1;
  logic [3:0] copy;
  wire [3:0] copy_net;
  logic [3:0] computed;
  assign copy = a;
  assign copy_net = a;
  assign computed = a | 4'd0;
  Sink s (.v(a), .w(a));

  final begin
    a = 7;
    if (copy !== 1) $fatal(1, "a variable assigned a was %0d, expected 1", copy);
    if (copy_net !== 1)
      $fatal(1, "a net assigned a was %0d, expected 1", copy_net);
    if (computed !== 1)
      $fatal(1, "a variable computed from a was %0d, expected 1", computed);
    if (s.v !== 1)
      $fatal(1, "an input variable connected to a was %0d, expected 1", s.v);
    if (s.w !== 1)
      $fatal(1, "an input net connected to a was %0d, expected 1", s.w);
    $display("All checks passed");
  end
endmodule
