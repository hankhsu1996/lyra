module Top;
  wire #3 delayed;  // refused: a net delay is not yet supported
  wire driven;

  assign delayed = 1;
  assign #3 driven = 1;
endmodule
