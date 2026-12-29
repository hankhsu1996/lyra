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

module Pairs (
    inout wire [1:0] p[2]
);
endmodule

module Top;
  wire [3:0] v;
  wire a, b;
  typedef logic two[2];

  Bit of_a_select (v[2]);
  Pair of_a_join ({a, v[0]});
  Bits of_a_pattern ('{a, b});
  Bit of_no_bit (v[9]);  // refused: a select of a net at an index that is unknown or out of range is not yet supported in a connection or an alias
  Bit of_a_shared_pattern[2] (two'{a, b});  // refused: an assignment pattern shared out over an array of instances is not yet supported in an 'inout' connection
  Pairs of_other_widths ('{v[2:0], a});  // refused: an assignment pattern naming a net of another width than the element it stands for is not yet supported in an 'inout' connection or an alias
endmodule
