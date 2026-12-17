// @remakes: $root Leaf
//
// A block a module's conditional generate builds (LRM 27.5) declares one more
// variable, which nothing outside it reads. The block is a class of the module,
// stated in the module's body, so that body is made again. What the module
// publishes of the block is its name, which did not change, so the module is
// the unit it was and the module holding it stays as it was; the design root
// names the new body.

module Leaf #(parameter bit On = 1) (output int o);
  if (On) begin : blk
    int a = 3;
    int b = 4;
    initial o = a;
  end
endmodule

module Top;
  int p;
  Leaf leaf (.o(p));
  initial #1 $display("%0d", p);
endmodule
