// @remakes: $root Top
//
// An array of instances (LRM 23.3.2) gains an element. How many objects a
// member stands for is part of what the module holding it publishes, so that
// module is another unit and its body is made again, and the design root
// builds one more object. Each element is an object of the same unit, which
// does not change.

module Leaf (output int o);
  assign o = 1;
endmodule

module Top;
  int o [3];
  Leaf leaves [3] (.o(o));
  initial #1 $display("%0d", o[0] + o[1] + o[2]);
endmodule
