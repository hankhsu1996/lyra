package Shared;
  int variable;
  wire [3:0] net;  // refused: a net declared in a package is not yet supported
endpackage

module Top;
  initial $display(Shared::variable, Shared::net);
endmodule
