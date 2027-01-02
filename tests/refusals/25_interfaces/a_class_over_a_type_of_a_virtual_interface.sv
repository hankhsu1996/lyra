interface Bus;
  typedef struct {int a;} Record;
  Record r;
endinterface

package P;
  class Box #(
      type T = int
  );
    static int made = 1;
  endclass

  class Driver #(  // refused: a class that depends on a type reached through a virtual interface is not yet supported
      type V = int
  );
    V bus;
    Box #(type (bus.r)) last;
  endclass
endpackage

module Top;
  Bus bus ();
  P::Driver #(virtual Bus) driver = new;
endmodule
