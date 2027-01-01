// @remakes: p
//
// A package's class gains a property after the one it had, of a struct the
// class did not name before, on a line it already has. A module creates an
// object of the class and calls a method of it, which reads nothing of where
// the class's properties lie or how large its objects are, since the class's
// own unit creates them. So the module means what it did.

package p;
  typedef struct { int a; string b; } pair_t;
  class B;
    int x = 1; pair_t y;
    function int get(); return x; endfunction
  endclass
endpackage

module Top;
  initial begin
    p::B b;
    b = new;
    $display("%0d", b.get());
  end
endmodule
