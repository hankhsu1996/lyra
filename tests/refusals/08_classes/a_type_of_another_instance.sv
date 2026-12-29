interface Bus;
  class Node;
    int v = 3;
  endclass
endinterface

module Leaf #(
    type T = int
);
  T node = new;  // refused: reaching, from here, the instance that holds a type another instance declares is not yet supported
  initial $display(node.v);
endmodule

module Middle (
    Bus bus
);
  typedef bus.Node Node;
  Node node = new;
  Leaf #(Node) leaf ();
endmodule

module Top;
  Bus bus ();
  Middle middle (bus);
endmodule
