// @remakes: $root Top
//
// A module is instantiated twice with two widths, each part of what it
// publishes: once inside a module of its own, and once in the top. The top's
// instance is dropped. The other unit of the definition is named by its
// definition and what it publishes, never by how many units of its definition
// the design holds, so it keeps its name, and so its body and the module
// holding it stay as they were. The top holds one child fewer, and the design
// root no longer states how that object is made.

module Leaf #(parameter int W = 8) (output logic [W-1:0] o);
  initial o = '1;
endmodule

module Holder;
  logic [7:0] o;
  Leaf #(.W(8)) leaf (.o(o));
endmodule

module Top;
  Holder holder ();
  logic [3:0] o;
  Leaf #(.W(4)) leaf (.o(o));
endmodule
