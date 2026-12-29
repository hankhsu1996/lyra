module BuiltIn;
  wire logic [3:0] net;
  assign net = 1;
endmodule

module Plain;
  nettype logic [3:0] plain_t;
  plain_t net;  // refused: a user-defined 'nettype' is not yet supported
endmodule

module Summed;
  function automatic real total(input real drivers[]);
    total = 0;
    foreach (drivers[i]) total += drivers[i];
  endfunction
  nettype real summed_t with total;
  summed_t net;  // refused: a user-defined 'nettype' is not yet supported
endmodule

module Joined;
  interconnect net;  // refused: an 'interconnect' net is not yet supported
endmodule

module Top;
  BuiltIn built_in ();
  Plain plain ();
  Summed summed ();
  Joined joined ();
endmodule
