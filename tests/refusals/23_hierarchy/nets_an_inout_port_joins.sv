module Bit (
    inout wire p
);
endmodule

module Pair (
    inout wire [1:0] p
);
endmodule

module Bits (
    inout wire p[2]
);
endmodule

module Top;
  wire [3:0] v;
  wire a, b;

  Bit of_a_select (v[2]);
  Pair of_a_join ({a, v[0]});
  Bit of_no_bit (v[9]);  // refused: a select of a net at an index that is unknown or out of range is not yet supported in a connection or an alias
  Bits of_a_pattern ('{a, b});  // refused: an assignment pattern naming nets is not yet supported in an 'inout' connection or an alias
endmodule
