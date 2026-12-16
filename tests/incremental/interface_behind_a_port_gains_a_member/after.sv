// @remakes: $root Bus Reader Top
//
// An interface (LRM 25.3) declares one more variable, which nothing outside it
// reads, and a module reaches an instance of it through an interface port and
// reads another of its members. What the interface publishes differs, so it is
// another unit and its body is made. The module behind the port reads through
// the interface's class, and the module holding both binds that port to an
// object of the class, so each names a class that is now another and each
// body is made again, as a C++ file including a changed header is compiled
// again; the design root states the new class.

interface Bus;
  int data = 5;
  int spare = 6;
endinterface

module Reader (Bus bus, output int o);
  assign o = bus.data;
endmodule

module Top;
  int p;
  Bus bus ();
  Reader reader (.bus(bus), .o(p));
  initial #1 $display("%0d", p);
endmodule
