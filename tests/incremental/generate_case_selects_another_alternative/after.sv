// @remakes: $root Leaf
//
// A module's case generate (LRM 27.5) is edited so that the value its one
// instance is handed selects another alternative. The instance builds another
// block, so its lowering is another body. The module holding it reaches the
// block by its name, which every alternative shares, so what the unit
// publishes is the same and so is its unit, and the holder stays as it was;
// the design root names the new body.

module Leaf #(parameter int K = 0) (output int o);
  case (K)
    1: begin : pick
      initial o = 11;
    end
    default: begin : pick
      initial o = 12;
    end
  endcase
endmodule

module Top;
  int p;
  Leaf #(.K(1)) a (.o(p));
  initial #1 $display("%0d", p);
endmodule
