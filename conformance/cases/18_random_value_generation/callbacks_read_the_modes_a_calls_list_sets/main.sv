// The arguments of randomize() control "the set of active random variables for
// the duration of the call", which is "conceptually equivalent to making a set
// of calls to the rand_mode() method" (LRM 18.11), and pre_randomize() and
// post_randomize() are called by it, within that duration (LRM 18.6.2). So
// rand_mode(), which answers the current active state (LRM 18.8), answers there
// what the list made active, and the modes set before the call once it is over.
module Top;
  class Listed;
    rand int x;
    rand int y;
    int plain;
    int before_x, before_y, after_x, after_y;
    function void pre_randomize();
      before_x = x.rand_mode();
      before_y = y.rand_mode();
    endfunction
    function void post_randomize();
      after_x = x.rand_mode();
      after_y = y.rand_mode();
    endfunction
  endclass

  initial begin
    static Listed listed = new;
    listed.x.rand_mode(0);

    if (listed.randomize() !== 1) $fatal(1, "a call with no list failed");
    if (listed.before_x !== 0 || listed.before_y !== 1)
      $fatal(1, "with no list the modes read %0d %0d", listed.before_x, listed.before_y);

    if (listed.randomize(x) !== 1) $fatal(1, "a call listing x failed");
    if (listed.before_x !== 1 || listed.before_y !== 0)
      $fatal(1, "listing x, pre_randomize read %0d %0d, expected 1 0", listed.before_x,
             listed.before_y);
    if (listed.after_x !== 1 || listed.after_y !== 0)
      $fatal(1, "listing x, post_randomize read %0d %0d, expected 1 0", listed.after_x,
             listed.after_y);
    if (listed.x.rand_mode() !== 0 || listed.y.rand_mode() !== 1)
      $fatal(1, "the call left the modes %0d %0d", listed.x.rand_mode(), listed.y.rand_mode());

    if (listed.randomize(null) !== 1) $fatal(1, "a call listing null failed");
    if (listed.before_x !== 0 || listed.before_y !== 0)
      $fatal(1, "listing null, pre_randomize read %0d %0d, expected 0 0", listed.before_x,
             listed.before_y);
    $display("All checks passed");
  end
endmodule
