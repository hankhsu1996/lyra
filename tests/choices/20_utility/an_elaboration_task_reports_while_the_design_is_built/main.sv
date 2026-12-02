// @reports-none: info warning
//
// An elaboration severity task reports while the design is elaborated (LRM
// 20.10.1), the one system task a constant function call does not ignore (LRM
// 13.4.3). Where that report lands is the tool's: the standard puts
// elaboration before simulation and says nothing of which command shows each.
// Lyra elaborates as it builds the program, so it reports each such task there,
// once for every instance whose elaboration reached it, whether the task stands
// in a generate block or in a function a constant needs, and the program run
// afterwards reports none of them again.
module Leaf #(parameter int W = 1);
  function automatic int Checked(int x);
    if (x > 2) $warning("W=%0d is wide", x);
    $info("W=%0d checked", x);
    return x;
  endfunction

  localparam int L = Checked(W);
  int l = L;

  if (W > 0) begin : g
    $info("W=%0d builds g", W);
  end
endmodule

module Top;
  Leaf #(.W(1)) narrow ();
  Leaf #(.W(3)) wide ();

  initial begin
    #1;
    if (narrow.l !== 1 || wide.l !== 3)
      $fatal(1, "the checked parameters were %0d and %0d, expected 1 and 3", narrow.l, wide.l);
    $display("All checks passed");
  end
endmodule
