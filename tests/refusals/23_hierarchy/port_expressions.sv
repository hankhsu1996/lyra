module Selected (
    output .low(v[1:0]),
    output .top(v[3])
);
  logic [3:0] v = 9;
endmodule

module Member (
    output .p(s.a)
);
  struct packed {
    logic a;
    logic b;
  } s;
endmodule

module Joined (
    output .p({a, b})
);
  logic a, b;
endmodule

module Pattern (
    output .p(two_t'{a, b})  // refused: a port expression other than a name, its selects or a concatenation of them is not yet supported
);
  typedef logic two_t[2];
  logic a, b;
endmodule

module Unknown (
    output .p(v[1'bx])  // refused: a port or modport expression selecting at an index that is unknown or does not fit in 32 bits is not yet supported
);
  logic [3:0] v = 9;
endmodule

module Empty (
    input .p()
);
endmodule

module Top;
  wire [1:0] low, joined;
  wire top, member, unknown;

  Selected selected (.low(low), .top(top));
  Member member_child (.p(member));
  Joined joined_child (.p(joined));
  wire pair[2];
  Pattern pattern_child (.p(pair));
  Unknown unknown_child (.p(unknown));
  Empty unconnected (.p());
endmodule
