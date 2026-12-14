// A second file including the same header, so a second compilation-unit scope
// holding its own `calls` and its own `count`. Nothing but this module counts
// into it, so it holds 1 however the two modules' processes interleave, and
// the check runs at time 0, before any final procedure prints the sentinel.
`include "counter.svh"

module Other;
  initial begin
    count();
    if (calls !== 1) $fatal(1, "Other saw calls = %0d, expected 1", calls);
  end
endmodule
