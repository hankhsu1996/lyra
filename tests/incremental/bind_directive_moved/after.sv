// @remakes:
//
// Two instances of one module each have a checker bound into them by a
// directive of its own (LRM 23.11), the two directives writing the same text,
// and both directives move down. Each connection to the checker's output names
// a net the target does not declare, which declares it there implicitly (LRM
// 6.10), so that declaration lies in the directive's text too. Where a
// directive's text lies is a fact of the object it was bound into, which the
// design states as each object is made and the code reads from the object, so
// no body's code moves, and neither does the design root's: only the data
// saying where text lies is written again.

module Checker (input int x, output int seen);
  assign seen = x;
  initial #1 $display("%0d", x);
endmodule

module Target;
  int v = 1;
endmodule

module Top;
  Target a ();
  Target b ();
endmodule


bind Top.a Checker c (.x(v + 1), .seen(copy));

bind Top.b Checker c (.x(v + 1), .seen(copy));
