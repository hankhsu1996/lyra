// An object of a class a module declares is of that instance's class from the
// moment it is created (LRM 6.22, 8.17 NOTE 2), so a method of any class of its
// lineage reaches the scope that class was written in even before that class's
// constructor begins. Code runs on the object that early: an argument a class
// hands its base, written in `super.new` (LRM 8.15) or in the `extends`
// specifier (LRM 8.17), reads the object as LRM 8.7's own example does, and a
// constructor's default is evaluated on the object before the constructor is
// entered (LRM 8.7, 13.5.3). Each position below calls a method of the base,
// which reads the port of the instance declaring the base, and two instances
// with different ports show that each object reaches its own.
package roots;
  class Root;
  endclass
endpackage

module Holder (input var int seed);
  int failures = 0;

  class B extends roots::Root;
    int got;
    int from_default;

    function int helper();
      return seed;
    endfunction

    function int casts_to_b();
      roots::Root r = this;
      B b;
      return $cast(b, r);
    endfunction

    function new(int x, int y = helper());
      got = x;
      from_default = y;
    endfunction
  endclass

  class ArgCalls extends B;
    function new();
      super.new(helper() + 1);
    endfunction
  endclass

  class ExtendsCalls extends B(helper() + 2);
  endclass

  class DefaultCalls extends B;
    function new(int z = helper() + 3);
      super.new(z);
    endfunction
  endclass

  class CastsInDefault extends B;
    function new(int ok = casts_to_b());
      super.new(ok);
    endfunction
  endclass

  class Mid extends B;
    function new(int x);
      super.new(x);
    endfunction
  endclass

  class Deep extends Mid;
    function new();
      super.new(helper() + 4);
    endfunction
  endclass

  class Own;
    int got;

    function int twice();
      return 2 * seed;
    endfunction

    function new(int v = twice());
      got = v;
    endfunction
  endclass

  function automatic void check_value(string what, int actual, int expected);
    if (actual !== expected) begin
      $display("seed %0d: %s was %0d, expected %0d", seed, what, actual,
               expected);
      failures++;
    end
  endfunction

  for (genvar i = 0; i < 1; i++) begin : g
    int bonus = 100;

    class InBlock extends B;
      function new();
        super.new(helper() + bonus);
      endfunction
    endclass

    initial begin
      InBlock b;
      #1 b = new();
      check_value("InBlock.got", b.got, seed + 100);
      check_value("InBlock.from_default", b.from_default, seed);
    end
  end

  // The port's value reaches `seed` at time 0, in an order with these
  // processes the standard leaves open (LRM 4.7), so the objects are made
  // after it.
  initial begin
    ArgCalls a;
    ExtendsCalls e;
    DefaultCalls d;
    CastsInDefault c;
    Deep p;
    Own o;
    #1;
    a = new();
    e = new();
    d = new();
    c = new();
    p = new();
    o = new();
    check_value("ArgCalls.got", a.got, seed + 1);
    check_value("ArgCalls.from_default", a.from_default, seed);
    check_value("ExtendsCalls.got", e.got, seed + 2);
    check_value("ExtendsCalls.from_default", e.from_default, seed);
    check_value("DefaultCalls.got", d.got, seed + 3);
    check_value("CastsInDefault.got", c.got, 1);
    check_value("Deep.got", p.got, seed + 4);
    check_value("Own.got", o.got, 2 * seed);
  end
endmodule

module Top;
  Holder u1 (.seed(10));
  Holder u2 (.seed(21));

  final begin
    if (u1.failures + u2.failures != 0)
      $fatal(1, "%0d checks failed", u1.failures + u2.failures);
    $display("All checks passed");
  end
endmodule
