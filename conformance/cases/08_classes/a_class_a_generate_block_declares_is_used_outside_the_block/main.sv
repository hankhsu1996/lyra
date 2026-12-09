// A class a generate block declares is a type of each object of the block, so
// its static properties are one set per block of each instance (LRM 6.22, 8.9,
// 27.4). Code outside the block names the class through a hierarchical name
// into it -- from the scope holding the block, or from another block of that
// scope -- and reaches the statics of the block the name leads to: of the one
// block a conditional builds, of the block a loop's index picks, and of a
// block nested in one, each apart from every other block's and from the other
// instance's. An object made from outside is of the block's class.
module M;
  if (1) begin : g
    class C;
      static int s = 5;
      int v = 3;
      static function int bump();
        s = s + 1;
        return s;
      endfunction
    endclass
    C h;
  end

  for (genvar i = 0; i < 2; ++i) begin : l
    class D;
      static int s = 10 + i;
    endclass
    D h;
    if (1) begin : inner
      class E;
        static int s = 20 + i;
      endclass
      E h;
    end
    function automatic int read_conditional();
      return g.h.s;
    endfunction
  end

  function automatic int made_from_outside();
    g.h = new;
    return g.h.v;
  endfunction
endmodule

module Top;
  M m1();
  M m2();

  initial begin
    if (m1.g.h.s !== 5) $fatal(1, "g.h.s was %0d, expected 5", m1.g.h.s);
    m1.g.h.s = 7;
    if (m1.g.h.s !== 7) $fatal(1, "g.h.s after a write was %0d", m1.g.h.s);
    if (m2.g.h.s !== 5)
      $fatal(1, "the other instance's g.h.s was %0d, expected 5", m2.g.h.s);
    if (m1.g.h.bump() !== 8) $fatal(1, "a static method through a handle");
    if (m1.made_from_outside() !== 3)
      $fatal(1, "an object made from outside its block");
    if (m1.l[0].h.s !== 10 || m1.l[1].h.s !== 11)
      $fatal(1, "each loop block keeps its own statics, read %0d and %0d",
             m1.l[0].h.s, m1.l[1].h.s);
    if (m1.l[0].inner.h.s !== 20 || m1.l[1].inner.h.s !== 21)
      $fatal(1, "a block nested in a loop block, read %0d and %0d",
             m1.l[0].inner.h.s, m1.l[1].inner.h.s);
    if (m1.l[1].read_conditional() !== 8)
      $fatal(1, "another block of the scope read %0d, expected 8",
             m1.l[1].read_conditional());
    $display("All checks passed");
  end
endmodule
