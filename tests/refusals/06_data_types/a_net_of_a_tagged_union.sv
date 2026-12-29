module Top;
  typedef union tagged {
    logic a;
    logic b;
  } tagged_t;
  typedef union tagged packed {
    logic a;
    logic b;
  } packed_tagged_t;

  wire packed_tagged_t packed_net;
  wire tagged_t net;  // refused: a net holding a tagged union is not yet supported
endmodule
