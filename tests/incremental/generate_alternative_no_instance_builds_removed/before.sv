// @remakes: $root Leaf Leaf
//
// A module's case generate (LRM 27.5) has three alternatives, and its two
// instances build the first two. The third, which no instance builds, is
// removed. Which alternative an object builds is chosen as it is made, from
// the value it is handed, so the choice is code of every lowering of the
// module, and with one alternative fewer it chooses otherwise for some value:
// both bodies are made again, and the design root names them. The block
// itself is no object of either instance, and what the module publishes is
// the name its blocks are reached by, so the unit is the unit it was and the
// module holding the two stays as it was.

module Leaf #(parameter int K = 0) (output int o);
  case (K)
    0: begin : pick
      initial o = 10;
    end
    1: begin : pick
      initial o = 11;
    end
    default: begin : pick
      initial o = 12;
    end
  endcase
endmodule

module Top;
  int p, q;
  Leaf #(.K(0)) a (.o(p));
  Leaf #(.K(1)) b (.o(q));
  initial #1 $display("%0d %0d", p, q);
endmodule
