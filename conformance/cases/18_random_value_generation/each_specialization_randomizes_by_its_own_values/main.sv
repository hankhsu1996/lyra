// A constraint block of a generic class reads the values and types each
// specialization was given (LRM 8.25, 18.5): the bound of a range, the size of
// a random array, and the constraints of the objects a type parameter names,
// which are randomized with the object holding them (LRM 18.4). An inline
// constraint adds to those (LRM 18.7), a block or a variable is turned off on
// one object (LRM 18.8, 18.9), a block a specialization inherits is the one of
// the specialization it extends (LRM 18.5.2), and `post_randomize` is each
// one's own (LRM 18.6.2).
package lib;
  class A;
    int v = 1;
    rand bit [3:0] r;
    constraint c {r inside {[1 : 3]};}
  endclass

  class B;
    int v = 2;
    rand bit [5:0] r;
    constraint c {r inside {[40 : 43]};}
  endclass

  class Base #(int N = 1);
    rand bit [7:0] x;
    constraint below {x < N;}
    static constraint above {x > 0;}
  endclass

  class Derived #(type T = A, int N = 1) extends Base #(N * 2);
    rand T part;
    rand T parts[];
    T kept[string];
    constraint sized {parts.size() == N; x != 1;}

    function new();
      part = new;
      parts = new[N];
      foreach (parts[i]) parts[i] = new;
    endfunction

    function void post_randomize();
      foreach (parts[i]) kept[$sformatf("k%0d", i)] = parts[i];
    endfunction

    function int total();
      total = 0;
      foreach (kept[k]) total += kept[k].v;
    endfunction
  endclass
endpackage

module Top;
  import lib::*;

  initial begin
    automatic Derived #(A, 2) a = new;
    automatic Derived #(B, 3) b = new;

    repeat (30) begin
      if (!a.randomize() || !b.randomize())
        $fatal(1, "each set of constraints can be met");
      if (!(a.x inside {[2 : 3]}) || !(b.x inside {[2 : 5]}))
        $fatal(1, "chose %0d and %0d, expected 2 to 3 and 2 to 5", a.x, b.x);
      if (a.parts.size() !== 2 || b.parts.size() !== 3)
        $fatal(1, "sized to %0d and %0d, expected 2 and 3", a.parts.size(),
               b.parts.size());
      if (!(a.part.r inside {[1 : 3]}) || !(b.part.r inside {[40 : 43]}))
        $fatal(1, "an object chose %0d and %0d, expected 1 to 3 and 40 to 43",
               a.part.r, b.part.r);
      foreach (b.parts[i])
        if (!(b.parts[i].r inside {[40 : 43]}))
          $fatal(1, "an element chose %0d, expected 40 to 43", b.parts[i].r);
    end
    if (a.total() !== 2 || b.total() !== 6)
      $fatal(1, "each keeps its own parts: %0d and %0d, expected 2 and 6",
             a.total(), b.total());

    if (a.randomize() with {x == 4;} !== 0)
      $fatal(1, "4 is no value of the one given 2");
    if (b.randomize() with {x == 4; part.r == 41;} !== 1 || b.x !== 4 ||
        b.part.r !== 41)
      $fatal(1, "4 and 41 are values of the one given 3, chose %0d and %0d",
             b.x, b.part.r);

    a.x.rand_mode(0);
    a.sized.constraint_mode(0);
    a.x = 1;
    if (a.randomize() !== 1 || a.x !== 1)
      $fatal(1, "a variable turned off keeps its 1, holds %0d", a.x);
    if (b.randomize() with {x == 1;} !== 0)
      $fatal(1, "a block turned off on one object holds on another");
    $display("All checks passed");
  end
endmodule
