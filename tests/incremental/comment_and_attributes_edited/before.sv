// @remakes:
//
// A comment is added inside one module, above its procedure, and that module's
// attributes are edited: one's value changed, one added on a line of its own,
// one removed. The standard names no attribute (LRM 5.12) and Lyra reads none,
// so no unit means anything else: the module edited, the one written before
// it and the one holding both.

module Earlier;
  logic [7:0] held;
  initial held = 8'd1;
endmodule

module Top;
  Earlier earlier ();
  Commented commented ();
endmodule

(* keep = 1 *)
module Commented;
  (* mark = "a" *) logic [7:0] held;
  initial (* full_case *) held = 8'd2 + (* fast *) 8'd0;
endmodule
