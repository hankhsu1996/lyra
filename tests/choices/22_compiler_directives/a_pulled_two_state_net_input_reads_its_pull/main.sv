// An input of a 2-state type with no port kind is a net of a type no net may
// have (LRM 23.2.2.3, 6.7.1), which Lyra runs as a net folding its drivers as
// a wire does, an x or z it makes taken as 0. Left unconnected under a pull
// (LRM 22.9), it holds what the pull places on each bit, at pull strength, and
// a stronger driver inside the module outweighs it. Lyra's choice: the pull is
// one more driver of that net, so a pulled-up `int` reads -1.
`unconnected_drive pull1
module Leaf (input int n, input int m);
  assign m = 5;
endmodule
`nounconnected_drive

module Top;
  Leaf leaf ();
  initial begin
    #1;
    if (leaf.n !== -1) $fatal(1, "a pulled-up int net read %0d, expected -1", leaf.n);
    if (leaf.m !== 5) $fatal(1, "a driven int net read %0d, expected 5", leaf.m);
    $display("All checks passed");
  end
endmodule
