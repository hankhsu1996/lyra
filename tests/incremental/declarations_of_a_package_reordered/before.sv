// @remakes: pkg
//
// Two methods of a package's class are written in the other order. A module
// holds an object of the class, so it holds the class's declaration as the
// package states it; the module calls neither method, so it means what it did.

package pkg;
  class Holder;
    int x = 1;
    function void narrow(logic [5:0] v);
    endfunction
    function void wide(logic [6:0] v);
    endfunction
  endclass
endpackage

module Top;
  pkg::Holder h = new;
  initial #1 $display("%0d", h.x);
endmodule
