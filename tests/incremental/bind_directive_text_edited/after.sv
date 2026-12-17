// @remakes: $root Target
//
// Two instances of one module each have a checker bound into them by a
// directive of its own (LRM 23.11), and one directive's connection is edited.
// A bound instance and its connections are code of the object it is bound
// into, so that object's lowering states other code and is a body of its own.
// The other object keeps its body and the checker keeps its own; the design
// root names the new body.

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
bind Top.b Checker c (.x(v + 2));
