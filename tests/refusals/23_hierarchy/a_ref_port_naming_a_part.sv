module Part (.p(v[3:0]));
  ref logic [7:0] v;
endmodule

module Top;
  logic [3:0] vector;
  Part part (vector);  // refused: a 'ref' port naming part of an internal name is not yet supported
endmodule
