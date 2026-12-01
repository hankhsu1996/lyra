// A formal's default is evaluated in the scope containing the subroutine
// declaration, each time a call omitting the argument is made (LRM 13.5.3),
// so it reads that scope's storage, whatever instance the call is written in.
// An always_comb or always_latch is sensitive to what a function it calls
// reads (LRM 9.2.2.2.1), a default among it: a function of another instance,
// of a package, or reached through an interface port, a DPI-C import of
// another instance or of a package (LRM 35.5.4), and a static method named
// through its class (LRM 8.23). A default calling a function of its own scope
// and naming a formal before it reads what that function reads, with the
// formal bound to what the call passed, and an import's open array before a
// defaulted formal takes no part in it. A default bound by reference is read
// through, and one the call writes back to -- an `output`, an `inout`, a `ref`
// the function writes -- lands in the declaring instance. A wait is woken by
// what evaluating its expression reads (LRM 9.4.2), a default among it,
// whatever the call is made on, and not by a write of the place an `output`
// default names, which the call only writes.
//
// Whether the defaults of other calls reach a list the standard does not say:
// a task's (the clause names only functions), a method's called on an object
// or through a virtual interface (it adds only "argument expressions passed"),
// a constructor's (a construction is a reference to a class object), and those
// reaching an `@*` (LRM 9.4.2.2, the identifiers that appear in the statement)
// or a continuous assignment (LRM 10.3.2, an operand in the right-hand
// expression). Nor does it say whether a sampled value of a call reads an
// omitted argument at its sampled value, as LRM 16.5.1 has an argument read,
// or as the callee's code. For each, either answer passes here, so long as the
// call gets the default's value where it runs.
package P;
  int base = 1;

  function automatic int f(int x = base);
    return x;
  endfunction

  import "DPI-C" function int package_twice(input int x = base);
endpackage

module Leaf;
  int mine = 1;
  int shared = 1;
  int written = 0;
  int both = 0;
  int bound = 0;
  int filled = -1;

  import "DPI-C" function int twice(input int x = mine);
  import "DPI-C" function int add(input int a, input int b = a + mine);
  import "DPI-C" function int size_plus(input int a[], input int n = mine);
  import "DPI-C" function void fill(output int x = filled);

  function automatic int plus_mine(int p);
    return p + mine;
  endfunction

  function automatic int through_a_call(int a, int b = plus_mine(a));
    return b;
  endfunction

  function automatic int read_through(const ref int place = shared);
    return place;
  endfunction

  function automatic int put(output int o = written);
    o = 3;
    return 1;
  endfunction

  function automatic int set_both(inout int io = both);
    io = 5;
    return 1;
  endfunction

  function automatic int set_bound(ref int r = bound);
    r = 7;
    return 1;
  endfunction

  int waited_out = 0;
  function automatic int put_waited(output int o = waited_out);
    o = 3;
    return 1;
  endfunction

  task automatic copy_mine(output int o, input int x = mine);
    o = x;
  endtask
endmodule

interface Bus;
  int base = 1;
  function automatic int f(int x = base);
    return x;
  endfunction
endinterface

module Reader (Bus b);
  int port_got;
  always_comb port_got = b.f();
endmodule

module Top;
  Leaf leaf ();
  Bus bus ();
  Reader reader (bus);
  virtual Bus vb = bus;

  int v = 1;
  function automatic int plus_v(int p);
    return p + v;
  endfunction

  class Counter;
    static function int at(int x = v);
      return x;
    endfunction
    function int through_a_call(int a, int b = plus_v(a));
      return b;
    endfunction
  endclass

  class Made;
    int got;
    function new(int x = v);
      got = x;
    endfunction
  endclass

  Counter counter = new;
  int three[3];

  int import_got, formal_got, cref_got, latch_got, static_got;
  int package_got, package_import_got, add_got, open_got;
  int put_got, both_got, bound_got;
  int method_got, vif_got, made_got, task_got, star_got, assign_got, sampled_got;
  bit woken = 0;
  bit method_woken = 0;
  bit clk = 0;

  always_comb import_got = leaf.twice();
  always_comb formal_got = leaf.through_a_call(1);
  always_comb cref_got = leaf.read_through();
  always_latch latch_got = leaf.read_through();
  always_comb static_got = Counter::at();
  always_comb package_got = P::f();
  always_comb package_import_got = P::package_twice();
  always_comb add_got = leaf.add(1);
  always_comb open_got = leaf.size_plus(three);
  always_comb put_got = leaf.put();
  always_comb both_got = leaf.set_both();
  always_comb bound_got = leaf.set_bound();
  always_comb leaf.fill();

  always_comb method_got = counter.through_a_call(1);
  always_comb vif_got = vb.f();
  always_comb begin
    Made m;
    m = new;
    made_got = m.got;
  end
  always_comb leaf.copy_mine(task_got);
  always @* star_got = leaf.twice();
  assign assign_got = leaf.twice();
  always @(posedge clk) sampled_got = $sampled(leaf.twice());

  initial begin
    wait (leaf.twice() == 8);
    woken = 1;
  end

  initial begin
    wait (counter.through_a_call(1) == 6);
    method_woken = 1;
  end

  initial wait (leaf.put_waited() == 2);

  initial begin
    #1;
    if (import_got !== 2 || formal_got !== 2 || cref_got !== 1 || latch_got !== 1 ||
        static_got !== 1 || package_got !== 1 || package_import_got !== 2 ||
        add_got !== 3 || open_got !== 4 || reader.port_got !== 1 || method_got !== 2 ||
        vif_got !== 1 || made_got !== 1 || task_got !== 1 || assign_got !== 2)
      $fatal(1, "at time zero: import %0d formal %0d cref %0d latch %0d static %0d package %0d package import %0d add %0d open %0d port %0d method %0d vif %0d made %0d task %0d assign %0d",
             import_got, formal_got, cref_got, latch_got, static_got, package_got,
             package_import_got, add_got, open_got, reader.port_got, method_got, vif_got,
             made_got, task_got, assign_got);
    leaf.mine = 4;
    leaf.shared = 6;
    v = 5;
    bus.base = 9;
    P::base = 5;
    clk = 1;
    #1;
    if (import_got !== 8)
      $fatal(1, "an import's default in another instance gave %0d, expected 8", import_got);
    if (formal_got !== 5)
      $fatal(1, "a default calling a function with a formal gave %0d, expected 5",
             formal_got);
    if (cref_got !== 6)
      $fatal(1, "a default bound by reference gave %0d, expected 6", cref_got);
    if (latch_got !== 6)
      $fatal(1, "an always_latch read a default bound by reference as %0d, expected 6",
             latch_got);
    if (static_got !== 5)
      $fatal(1, "a static method's default gave %0d, expected 5", static_got);
    if (package_got !== 5)
      $fatal(1, "a package function's default gave %0d, expected 5", package_got);
    if (package_import_got !== 10)
      $fatal(1, "a package import's default gave %0d, expected 10", package_import_got);
    if (add_got !== 6)
      $fatal(1, "an import's default naming a formal gave %0d, expected 6", add_got);
    if (open_got !== 7)
      $fatal(1, "an import's default after an open array gave %0d, expected 7", open_got);
    if (reader.port_got !== 9)
      $fatal(1, "a default through an interface port gave %0d, expected 9", reader.port_got);
    if (leaf.written !== 3 || leaf.both !== 5 || leaf.bound !== 7 || leaf.filled !== 77)
      $fatal(1, "defaults written back hold output %0d inout %0d ref %0d import output %0d",
             leaf.written, leaf.both, leaf.bound, leaf.filled);
    if (!woken) $fatal(1, "a wait on an import's default was never woken");
    if (!method_woken) $fatal(1, "a wait on a method's default was never woken");
    leaf.waited_out = 20;
    #1;
    if (leaf.waited_out !== 20)
      $fatal(1, "a write of what an output default names evaluated the wait again, holding %0d",
             leaf.waited_out);
    if (method_got !== 2 && method_got !== 6)
      $fatal(1, "a method's default on an object gave %0d", method_got);
    if (vif_got !== 1 && vif_got !== 9)
      $fatal(1, "a virtual interface method's default gave %0d", vif_got);
    if (made_got !== 1 && made_got !== 5)
      $fatal(1, "a constructor's default gave %0d", made_got);
    if (task_got !== 1 && task_got !== 4)
      $fatal(1, "a task's default gave %0d", task_got);
    if (star_got !== 0 && star_got !== 8)
      $fatal(1, "an @* over an import's default holds %0d", star_got);
    if (assign_got !== 2 && assign_got !== 8)
      $fatal(1, "a continuous assignment over an import's default holds %0d", assign_got);
    if (sampled_got !== 2 && sampled_got !== 8)
      $fatal(1, "a sampled value of an import's default gave %0d", sampled_got);
    $display("All checks passed");
  end
endmodule
