// @remakes: $root Leaf Leaf
//
// A module handed a value is held by another module, which passes on the value
// it is handed, and the top holds two instances of that holder with two values.
// While the value is only read by the code, every instance of each module is
// one class. The held module then declares a variable whose width the value
// sets, so its two instances publish differently and are two classes, each
// with a body of its own. The holder states only that it holds an instance of
// the held module, so its two instances stay one class whose code is unchanged,
// and the design root states which class each held instance is.

module Leaf #(parameter int K = 1);
  int a = K;
  logic [K-1:0] b;
endmodule

module Mid #(parameter int K = 1);
  Leaf #(.K(K)) leaf ();
endmodule

module Top;
  Mid #(.K(1)) m1 ();
  Mid #(.K(2)) m2 ();
endmodule
