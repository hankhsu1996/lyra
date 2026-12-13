// A reduction of an array with no elements answers what the same call answers
// in a procedure, the type's default, which LRM 7.12.3 leaves unstated: a
// constraint reads a reduction as an expression over the elements (LRM
// 18.5.7.2), and an expression means there what it means anywhere (LRM 18.3).
// It holds for an array no variable of the problem lies in and for a random
// array whose size the call chooses as zero (LRM 18.5.7.1), whatever operator
// the method folds by.
module Top;
  class Reductions;
    rand int sum_of, product_of, and_of, or_of, xor_of;
    int state[];
    constraint over_state {
      sum_of == state.sum();
      product_of == state.product();
      and_of == state.and();
      or_of == state.or();
      xor_of == state.xor();
    }
  endclass

  class Chosen;
    rand bit [7:0] lanes[];
    rand int product_of, and_of;
    constraint sized { lanes.size() == 0; }
    constraint over_lanes {
      product_of == lanes.product() with (int'(item));
      and_of == lanes.and() with (int'(item));
    }
  endclass

  initial begin
    Reductions r;
    Chosen c;
    r = new;
    c = new;
    r.sum_of = 77;
    r.product_of = 77;
    r.and_of = 77;
    r.or_of = 77;
    r.xor_of = 77;
    if (r.randomize() !== 1) $fatal(1, "randomize() over the state array failed");
    if (r.sum_of !== r.state.sum()) $fatal(1, "sum() was %0d", r.sum_of);
    if (r.product_of !== r.state.product())
      $fatal(1, "product() was %0d, the procedure's %0d", r.product_of,
             r.state.product());
    if (r.and_of !== r.state.and())
      $fatal(1, "and() was %0d, the procedure's %0d", r.and_of, r.state.and());
    if (r.or_of !== r.state.or()) $fatal(1, "or() was %0d", r.or_of);
    if (r.xor_of !== r.state.xor()) $fatal(1, "xor() was %0d", r.xor_of);
    c.product_of = 77;
    c.and_of = 77;
    if (c.randomize() !== 1) $fatal(1, "randomize() over the chosen array failed");
    if (c.lanes.size() !== 0) $fatal(1, "lanes held %0d", c.lanes.size());
    if (c.product_of !== c.lanes.product() with (int'(item)))
      $fatal(1, "product() of no lanes was %0d", c.product_of);
    if (c.and_of !== c.lanes.and() with (int'(item)))
      $fatal(1, "and() of no lanes was %0d", c.and_of);
    $display("All checks passed");
  end
endmodule
