// @remakes: $root Top
//
// A property of a class is declared random, and nothing else changes. A call
// of `randomize()` on an object of the class now gives it a new value (LRM
// 18.4), so the module declaring the class means something else although no
// statement of it changed.

module Top;
  class Packet;
    rand bit [7:0] value;
  endclass

  initial begin
    Packet p;
    p = new;
    void'(p.randomize());
    $display("%0d", p.value);
  end
endmodule
