// @remakes: $root Leaf Top
//
// A module is instantiated once, inside a module of its own, with a width that
// is part of what it publishes. A second instance of it, with another width, is
// added to the top. The new instance is another unit of the same definition,
// so its body is made; but a unit is named by its definition and what it
// publishes, never by how many units of its definition the design holds, so the
// first unit keeps its name, and so its body and the module holding it stay as
// they were. The top holds another child, and the design root states how its
// object is made.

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
