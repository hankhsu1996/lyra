// @remakes: $root Bus Reader Top
//
// A modport expression of an interface now names another part of the
// interface's variable, and nothing else changes. A module reading the port
// through the modport reads that part now (LRM 25.5.4), so it means something
// else although none of its own text changed, and so does the module
// connecting the interface to that port through the modport.

interface Bus;
  logic [7:0] x = 8'hA5;
  modport reader(input .a(x[3:0]));
endinterface

module Reader (Bus.reader p);
  initial #1 $display("%h", p.a);
endmodule

module Top;
  Bus bus ();
  Reader r (.p(bus));
endmodule
