// @remakes: $root Leaf Mid
//
// A module's variable takes another type, and the module holding an instance
// of it reads that variable by a hierarchical name (LRM 23.6). The edited
// module is another class, and the holder's code, which reads the variable as
// that class states it, is made again. The holder's own class states only that
// it holds an instance of the edited module, so the top holding the holder
// stays as it was.

module Leaf;
  longint a = 1;
endmodule

module Mid;
  Leaf leaf ();
  longint seen;
  initial #1 seen = leaf.a;
endmodule

module Top;
  Mid mid ();
endmodule
