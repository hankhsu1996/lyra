// A formal's default is evaluated in the scope containing the subroutine
// declaration (LRM 13.5.3), as part of the subroutine a call reaches, and the
// standard does not say whether what it reads reaches a list that follows no
// function: an always_comb's for a task (LRM 9.2.2.2.1 names only functions),
// for a method called on an object or through a virtual interface (it adds only
// "argument expressions passed"), for a constructor (a construction is a
// reference to a class object), an `@*`'s (LRM 9.4.2.2, the identifiers that
// appear in the statement) and a continuous assignment's (LRM 10.3.2, an
// operand in the right-hand expression); nor whether a sampled value of a call
// reads an omitted argument at its sampled value, as LRM 16.5.1 has an
// argument read. Lyra's choice: a default is the subroutine's code, read only
// where the list follows the subroutine, so none of these runs again when what
// the default reads changes, and a sampled value of the call reads it as the
// callee's code reads what it reads, at its current value. A list built once
// follows no handle (LRM 9.2.2.2.1), and none reads another unit's code.
module Leaf;
  int mine = 1;

  import "DPI-C" function int twice(input int x = mine);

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

module Top;
  Leaf leaf ();
  Bus bus ();
  virtual Bus vb = bus;

  int v = 1;
  function automatic int plus_v(int p);
    return p + v;
  endfunction

  class Counter;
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
  int method_got, vif_got, made_got, task_got, star_got, assign_got, sampled_got;
  bit clk = 0;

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
    #1;
    leaf.mine = 4;
    v = 5;
    bus.base = 9;
    clk = 1;
    #1;
    if (method_got !== 2)
      $fatal(1, "a method's default on an object ran the block, holding %0d", method_got);
    if (vif_got !== 1)
      $fatal(1, "a virtual interface method's default ran the block, holding %0d", vif_got);
    if (made_got !== 1)
      $fatal(1, "a constructor's default ran the block, holding %0d", made_got);
    if (task_got !== 1)
      $fatal(1, "a task's default ran the block, holding %0d", task_got);
    if (star_got !== 0)
      $fatal(1, "an import's default ran an @*, holding %0d", star_got);
    if (assign_got !== 2)
      $fatal(1, "an import's default ran a continuous assignment, holding %0d", assign_got);
    if (sampled_got !== 8)
      $fatal(1, "a sampled value of an import's default gave %0d, expected 8", sampled_got);
    $display("All checks passed");
  end
endmodule
