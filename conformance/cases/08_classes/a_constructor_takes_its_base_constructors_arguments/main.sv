// A constructor that writes `default` in its argument list takes every argument
// of the constructor its class extends, in their order and with their
// directions, types, names and default values (LRM 8.17). A default is still
// the base's: it is evaluated in the scope the base constructor was declared in
// (LRM 13.5.3), so it reads the base's earlier arguments, the object through
// the base's methods, and the instance that declares the base. The arguments
// reach the base constructor as themselves however the source asks for it: by
// `super.new(default)`, by a constructor writing `default` and no `super.new`,
// which has that call inserted, or by `default` in the `extends` specifier,
// with or without a constructor of the class's own.
package bases;
  class B;
    int got_x;
    int got_y;
    int got_w;

    function int bump();
      return 40;
    endfunction

    function new(int x, int y = x + 1, int w = bump());
      got_x = x;
      got_y = y;
      got_w = w;
    endfunction
  endclass

  class Counting;
    function new(ref int counter);
      counter++;
    endfunction
  endclass

  class Wide #(int W = 8);
    bit [W-1:0] v;

    function new(bit [W-1:0] start = '1);
      v = start;
    endfunction
  endclass
endpackage

package derived;
  import bases::*;

  class Explicit extends B;
    function new(default);
      super.new(default);
    endfunction
  endclass

  class Implied extends B;
    function new(default);
    endfunction
  endclass

  class ExtendsWithOwn extends B(default);
    int size;

    function new(int size, default);
      this.size = size;
    endfunction
  endclass

  class ExtendsBare extends B(default);
  endclass

  class OverBare extends ExtendsBare;
    function new(default);
    endfunction
  endclass

  class Starts extends Wide #(4)(default);
  endclass

  class TakesStarts extends Starts;
  endclass

  class After extends B;
    bit enable;

    function new(default, bit enable = 1);
      super.new(default);
      this.enable = enable;
    endfunction
  endclass

  class Mid extends B;
    int size;

    function new(int size = 9, default);
      super.new(default);
      this.size = size;
    endfunction
  endclass

  class Leaf extends Mid;
    function new(default);
    endfunction
  endclass

  class Counts extends Counting;
    function new(default);
      super.new(default);
    endfunction
  endclass

  class Narrow extends Wide #(4);
    function new(default);
      super.new(default);
    endfunction
  endclass

  class Keys extends semaphore;
    function new(default);
    endfunction
  endclass
endpackage

module Holder (input var int seed);
  int failures = 0;

  class HB;
    int got;
    int from_default;

    function new(int x, int y = seed);
      got = x;
      from_default = y;
    endfunction
  endclass

  class HBare extends HB(default);
  endclass

  function automatic void check_value(string what, int actual, int expected);
    if (actual !== expected) begin
      $display("seed %0d: %s was %0d, expected %0d", seed, what, actual,
               expected);
      failures++;
    end
  endfunction

  initial begin
    HBare hb;
    #1 hb = new(7);
    check_value("HBare.got", hb.got, 7);
    check_value("HBare.from_default", hb.from_default, seed);
  end

  for (genvar i = 0; i < 1; i++) begin : g
    int inner = 100;

    class InBlock extends HB;
      int extra;

      function new(int extra = inner, default);
        super.new(default);
        this.extra = extra;
      endfunction
    endclass

    // The port's value reaches `seed` at time 0, in an order with this
    // process the standard leaves open (LRM 4.7), so the object is made after
    // it.
    initial begin
      InBlock b;
      #1 b = new(, 5);
      check_value("InBlock.extra", b.extra, 100);
      check_value("InBlock.got", b.got, 5);
      check_value("InBlock.from_default", b.from_default, seed);
    end
  end
endmodule

module Top;
  import bases::*;
  import derived::*;

  Holder u1 (.seed(10));
  Holder u2 (.seed(21));

  int failures = 0;

  function automatic void check_value(string what, int actual, int expected);
    if (actual !== expected) begin
      $display("%s was %0d, expected %0d", what, actual, expected);
      failures++;
    end
  endfunction

  initial begin
    Explicit e;
    Explicit e_all;
    Implied im;
    ExtendsWithOwn own;
    ExtendsBare bare;
    After a;
    After a_all;
    Leaf l;
    Counts c;
    Narrow n;
    Keys none;
    Keys two;
    OverBare ob;
    TakesStarts ts;
    int counter;

    counter = 4;
    e = new(5);
    check_value("Explicit.got_x", e.got_x, 5);
    check_value("Explicit.got_y", e.got_y, 6);
    check_value("Explicit.got_w", e.got_w, 40);

    e_all = new(5, 7, 8);
    check_value("Explicit all.got_y", e_all.got_y, 7);
    check_value("Explicit all.got_w", e_all.got_w, 8);

    im = new(5, , 1);
    check_value("Implied.got_x", im.got_x, 5);
    check_value("Implied.got_y", im.got_y, 6);
    check_value("Implied.got_w", im.got_w, 1);

    own = new(2, 5);
    check_value("ExtendsWithOwn.size", own.size, 2);
    check_value("ExtendsWithOwn.got_x", own.got_x, 5);
    check_value("ExtendsWithOwn.got_y", own.got_y, 6);

    bare = new(8);
    check_value("ExtendsBare.got_x", bare.got_x, 8);
    check_value("ExtendsBare.got_y", bare.got_y, 9);
    check_value("ExtendsBare.got_w", bare.got_w, 40);

    a = new(5);
    check_value("After.got_y", a.got_y, 6);
    check_value("After.got_w", a.got_w, 40);
    check_value("After.enable", a.enable, 1);

    a_all = new(5, 7, 8, 0);
    check_value("After all.got_w", a_all.got_w, 8);
    check_value("After all.enable", a_all.enable, 0);

    l = new(, 5);
    check_value("Leaf.size", l.size, 9);
    check_value("Leaf.got_x", l.got_x, 5);
    check_value("Leaf.got_y", l.got_y, 6);
    check_value("Leaf.got_w", l.got_w, 40);

    c = new(counter);
    check_value("Counts counter", counter, 5);

    n = new();
    check_value("Narrow.v", n.v, 15);

    none = new();
    two = new(2);
    check_value("Keys default", none.try_get(1), 0);
    check_value("Keys two", two.try_get(2), 1);

    ob = new(8);
    check_value("OverBare.got_y", ob.got_y, 9);
    check_value("OverBare.got_w", ob.got_w, 40);

    ts = new();
    check_value("TakesStarts.v", ts.v, 15);
  end

  final begin
    if (failures + u1.failures + u2.failures != 0)
      $fatal(1, "%0d checks failed", failures + u1.failures + u2.failures);
    $display("All checks passed");
  end
endmodule
