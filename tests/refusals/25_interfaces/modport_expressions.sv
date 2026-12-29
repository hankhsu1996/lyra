interface Bus;
  struct packed {
    logic a;
    logic b;
  } s;
  logic [3:0] v, w;
  modport whole(input .p(v));
  modport joined(output .p({v[1:0], w}));
  modport nothing(input .p());
  modport member(output .p(s.a));  // refused: a modport expression other than a name, its selects or a concatenation of them is not yet supported
endinterface

module Top;
  Bus bus ();
endmodule
