// @remakes: $root Top
//
// One module builds one alternative of a conditional generate for the value it
// is handed (LRM 27.5), and two modules each hold one instance of it, handed
// values that build the two alternatives, so the unit has two bodies. The top
// builds the two holders in the other order. A body is named by its unit and
// the code it compiles, never by where in the design's order it was met, so
// neither body of the module is named again, and neither holder, which name the
// unit and not a body. The top's members are in another order, and the design
// root states its objects in that order.

module Leaf #(parameter int K = 0) (output int o);
  if (K % 2 != 0) begin : parity
    initial o = 1;
  end else begin : parity
    initial o = 2;
  end
endmodule

module Odd;
  int o;
  Leaf #(.K(1)) leaf (.o(o));
endmodule

module Even;
  int o;
  Leaf #(.K(2)) leaf (.o(o));
endmodule

module Top;
  Odd odd ();
  Even even ();
endmodule
