module Top;
  class Node;
    int a;
  endclass

  Node node = new;
  logic [7:0] variable[4];
  wire logic [7:0] net[4];
  wire logic [7:0] net_part[4];
  logic [31:0] v;
  int bits;

  initial {<<8{variable with [0 : 3]}} = v;
  assign {<<8{net}} = v;
  assign {<<8{net_part with [0 : 3]}} = v;  // refused: a 'with' range on a net in a stream target is not yet supported
  initial bits = int'({<<{node}});  // refused: streaming the object a class handle refers to is not yet supported
endmodule
