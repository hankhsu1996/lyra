// A past value of a member reached through a virtual interface is the sampled
// value of that access at the earlier tick (LRM 16.9.3): the handle as it was
// then, where it is a static variable, and the member of the instance it named.
// Where the handle is automatic, its current value is taken instead (LRM
// 16.5.1), so the member is the one of the instance it names now, as of the
// earlier tick. A handle that held null at a tick nobody reads at, or before
// the first tick, is no error. A member that is a net has the same past value
// its driver gave it, except before the first tick, where a net's default
// sampled value is its type's default rather than any value its driver gives
// (LRM 16.5.1).
//
// Each counter is advanced by a nonblocking assignment on every positive edge,
// `a.x` by one and `b.x` by three, both from 0, and each instance's `w` shows
// its `x`. On the k-th edge a counter's value one tick earlier is what it held
// after k - 2 edges, and its initial value while there is no such tick.
interface Bus;
  logic [3:0] x = 0;
  wire [3:0] w;
  assign w = x;
endinterface

module Top;
  logic clk = 0;
  Bus a();
  Bus b();
  virtual Bus vif;

  default clocking @(posedge clk);
  endclocking

  function automatic logic [3:0] past_through(virtual Bus v);
    return $past(v.x);
  endfunction

  function automatic logic [3:0] past_net_through(virtual Bus v);
    return $past(v.w);
  endfunction

  function automatic bit changed_through(virtual Bus v);
    return $changed(v.x);
  endfunction

  always @(posedge clk) begin
    a.x <= a.x + 1;
    b.x <= b.x + 3;
  end

  // The handle is null at the first edge, names `a` from the second, and `b`
  // from the fourth.
  initial begin
    #2 vif = a;
    #4 vif = b;
  end

  int edges = 0;
  int wrong = 0;

  // What a counter starting at `initial_value` and advanced by `step` held
  // `back` ticks before the current edge.
  function automatic logic [3:0] held(int initial_value, int step, int back);
    int advanced = edges - 1 - back;
    return 4'(initial_value + step * (advanced < 0 ? 0 : advanced));
  endfunction

  task automatic expect_value(logic [3:0] got, logic [3:0] expected, string what);
    if (got !== expected) begin
      $display("edge %0d: %s is %0d, expected %0d", edges, what, got, expected);
      wrong = wrong + 1;
    end
  endtask

  always @(posedge clk) begin
    edges = edges + 1;
    if (edges >= 3 && edges <= 4) expect_value($past(vif.x), held(0, 1, 1), "$past(vif.x)");
    if (edges == 5) expect_value($past(vif.x), held(0, 3, 1), "$past(vif.x)");
    expect_value(past_through(a), held(0, 1, 1), "$past(v.x) of a");
    expect_value(past_through(b), held(0, 3, 1), "$past(v.x) of b");
    expect_value(
        past_net_through(a), edges == 1 ? 4'bx : held(0, 1, 1), "$past(v.w) of a");
    expect_value(
        past_net_through(b), edges == 1 ? 4'bx : held(0, 3, 1), "$past(v.w) of b");
    if (changed_through(b) !== (edges >= 2)) wrong = wrong + 1;
  end

  always #1 clk = ~clk;
  initial #10 $finish;

  final begin
    if (edges != 5) $fatal(1, "the clock reached %0d positive edges, expected 5", edges);
    if (wrong != 0) $fatal(1, "%0d past reads through a virtual interface were wrong", wrong);
    $display("All checks passed");
  end
endmodule
