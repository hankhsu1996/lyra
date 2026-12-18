// @remakes: $root Holder
//
// The typedef a variable is declared with is renamed, and nothing else: the
// values the variable holds and the code reading it stay as they were. A
// reader reaching the design by name is told the type as the declaration
// wrote it (LRM 37.25), so the module declaring the variable means something
// else, and so does the design root, which names the body each object runs;
// the module holding it does not.

module Holder;
  typedef logic [7:0] octet_t;
  octet_t value;
  initial value = 8'h5a;
endmodule

module Top;
  Holder h ();
endmodule
