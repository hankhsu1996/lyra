interface Bus;
  wire [3:0] v, w;
  modport whole(inout v);
  modport joined(inout .p({v, w}));
endinterface

module Low (
    inout wire [3:0] low
);
endmodule

module All (
    inout wire [7:0] all
);
endmodule

module Reads (
    input wire [3:0] low
);
endmodule

module Drives (
    output wire [3:0] low
);
  assign low = 5;
endmodule

module Child (
    Bus.whole whole,
    Bus.joined joined
);
  initial $display(whole.v, joined.p[3:0]);
  Low of_a_net (whole.v);
  All of_joined (joined.p);
  Reads of_a_select_read (joined.p[3:0]);
  Drives of_a_select_driven (joined.p[7:4]);
  Low of_a_select (joined.p[3:0]);  // refused: a connection to a select of a name a modport joins several nets under is not yet supported
endmodule

module Top;
  Bus bus ();
  Child child (bus, bus);
endmodule
