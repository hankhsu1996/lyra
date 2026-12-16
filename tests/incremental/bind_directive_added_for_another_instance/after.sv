// @remakes: $root
//
// One of two instances of a module has a checker bound into it (LRM 23.11), and
// a directive writing the same text is added for the other. The other instance
// now holds what the first does, so it is a lowering of the first one's unit
// and comes out as its code: where each directive's text lies is a fact of the
// object it was bound into, which the design states as each object is made, so
// the two share one body, which keeps its name. The design root states how the
// second instance is made.

module Checker (input int x);
  initial #1 $display("%0d", x);
endmodule

module Target;
  int v = 1;
endmodule

module Top;
  Target a ();
  Target b ();
endmodule

bind Top.a Checker c (.x(v + 1));
bind Top.b Checker c (.x(v + 1));
