// rand_mode() and constraint_mode() called as functions answer a state of the
// object (LRM 18.8, 18.9), so a constraint reads one as it reads any value,
// the state it holds when randomize() is called. Where a random variable
// decides whose state is asked, the one asked is the object the answer picks
// (LRM 18.4).
module Top;
  class Node;
    rand bit [3:0] x;
    constraint bound { x < 4; }
  endclass

  class Reads;
    rand bit [3:0] a;
    rand bit [3:0] own;
    rand bit [3:0] block;
    constraint c {
      own == (a.rand_mode() ? 3 : 9);
      block == (limit.constraint_mode() ? 4 : 10);
    }
    constraint limit { a < 8; }
  endclass

  class Picks;
    Node nodes[2];
    rand bit i;
    rand bit [3:0] variable;
    rand bit [3:0] block;
    constraint c {
      i == 1;
      variable == (nodes[i].x.rand_mode() ? 5 : 6);
      block == (nodes[i].bound.constraint_mode() ? 7 : 8);
    }
  endclass

  int failed = 0;
  logic [3:0] own_on = 'x, own_off = 'x, block_on = 'x, block_off = 'x;
  logic [3:0] variable = 'x, block = 'x;

  initial begin
    Reads r;
    Picks p;
    r = new;
    if (r.randomize() !== 1) failed++;
    own_on = r.own;
    block_on = r.block;
    r.a.rand_mode(0);
    r.limit.constraint_mode(0);
    if (r.randomize() !== 1) failed++;
    own_off = r.own;
    block_off = r.block;

    p = new;
    foreach (p.nodes[n]) p.nodes[n] = new;
    p.nodes[1].x.rand_mode(0);
    p.nodes[1].bound.constraint_mode(0);
    p.i = 0;
    if (p.randomize() !== 1) failed++;
    variable = p.variable;
    block = p.block;
  end

  final begin
    if (failed !== 0) $fatal(1, "%0d calls of 3 failed", failed);
    if (own_on !== 3 || own_off !== 9)
      $fatal(1, "a variable's mode read %0d on and %0d off, expected 3 and 9",
             own_on, own_off);
    if (block_on !== 4 || block_off !== 10)
      $fatal(1, "a block's mode read %0d on and %0d off, expected 4 and 10",
             block_on, block_off);
    if (variable !== 6 || block !== 8)
      $fatal(1, "the picked object's modes read %0d and %0d, expected 6 and 8",
             variable, block);
    $display("All checks passed");
  end
endmodule
