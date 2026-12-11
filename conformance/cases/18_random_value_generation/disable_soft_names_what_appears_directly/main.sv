// A `disable soft` discards each soft constraint of lower priority, one stated
// before it in its class (LRM 18.5.13.1), in which the variable it names
// directly appears, and none in which the variable appears only in the
// condition the soft constraint is under (LRM 18.5.13.2): of `p -> soft q` and
// `soft !p || q`, disabling p discards the second alone. A variable appears
// directly wherever its name is written, whatever the expression comes to and
// whether or not the call chooses it, an argument of a function included, and
// in a reduction's `with` clause a variable whose part the clause selects for
// each element; and so does an index a part is reached at, whether the part is
// an element, an array whose size or sum is read, or a member of the object a
// handle at that index names. A whole array or structure is every element or
// member of it, and the size of a dynamic array or a queue besides (LRM 18.4);
// an array that is an element of another is that element alone, so a soft
// constraint on its neighbour is kept, and so is one on an element whose index
// a reduction of a state array settles: that index is a value, so the
// constraint names the one element it selects, whatever the `with` clause
// inside it binds (LRM 7.12.4). A disable under a condition discards only
// where the condition holds, as any constraint under one holds only there
// (LRM 18.5.5, 18.5.6). A soft `dist` is a soft constraint (LRM 18.5.13): it is
// discarded the same way, and it ranks among the others where it is written, so
// a later soft constraint outranks it (LRM 18.5.13.1).
module Top;
  class Guarded;
    rand bit p;
    rand bit q;
    constraint c_1 { p -> soft q; }
    constraint c_2 { soft !p || !q; }
    constraint c_3 { disable soft p; p == 1; }
  endclass

  class Direct;
    rand bit [3:0] p;
    rand bit [3:0] r;
    rand bit [3:0] s;
    rand bit [3:0] t;
    function automatic bit [3:0] same(bit [3:0] x);
      return x;
    endfunction
    constraint kept { soft (p - p) + r == 1; soft p == s; soft same(p) == t; }
    constraint dropped { disable soft p; }
  endclass

  class Wholes;
    typedef struct {
      rand bit [3:0] a;
      rand bit [3:0] b;
    } pair_t;
    rand bit [3:0] items[2];
    rand pair_t pair;
    rand bit [3:0] mask;
    rand bit [3:0] w[3];
    rand bit [3:0] list[];
    rand bit [3:0] rows[2][$];
    rand bit [3:0] cells[4];
    int picks[2] = '{1, 2};
    constraint shape {
      list.size() inside {[1:3]};
      foreach (rows[i]) rows[i].size() == 1;
    }
    constraint kept {
      soft items[0] == 7;
      soft pair.b == 9;
      soft w.sum() with (int'(mask[item.index])) == 3;
      soft list[0] == 7;
      soft list.size() == 3;
      soft rows[0][0] == 7;
      soft rows[1][0] == 7;
      soft cells[picks.sum() with (item)] == 7;
    }
    constraint dropped {
      disable soft items;
      disable soft pair;
      disable soft mask;
      disable soft list;
      disable soft rows[0];
      disable soft cells[0];
    }
  endclass

  class Conditional;
    rand bit [3:0] x;
    rand bit [3:0] y;
    rand bit g;
    bit off;
    constraint kept { soft x == 5; soft y == 5; }
    constraint dropped {
      if (off) disable soft x;
      g -> disable soft y;
    }
  endclass

  class Item;
    rand bit [3:0] x;
  endclass

  class Reached;
    rand bit [3:0] grid[2][3];
    rand bit [3:0] lists[2][];
    rand Item items[2];
    rand bit row;
    constraint shape { foreach (lists[i]) lists[i].size() inside {[1:3]}; }
    constraint kept {
      soft grid[row].sum() with (int'(item)) == 0;
      soft lists[row].size() == 1;
      soft items[row].x == 1;
    }
    constraint dropped { disable soft row; }
    function new();
      foreach (items[i]) items[i] = new;
    endfunction
  endclass

  class Distributed;
    rand bit [3:0] x;
    rand bit [3:0] y;
    constraint first { soft x dist {5 := 1}; soft y dist {5 := 1}; }
    constraint later { disable soft x; soft y == 3; }
  endclass

  int calls;
  int q_set;
  int r_one;
  int s_same;
  int t_same;
  int x_five;
  int y_three;
  int item_seven;
  int member_nine;
  int mask_full;
  int list_seven;
  int list_three;
  int row_seven;
  int neighbour_seven;
  int cell_seven;
  int row_zero;
  int size_one;
  int x_one;
  int held_five;
  int clear_unkept;

  initial begin
    Guarded g;
    Direct d;
    Wholes h;
    Reached e;
    Conditional c;
    Distributed w;
    g = new;
    d = new;
    h = new;
    e = new;
    c = new;
    w = new;
    calls = -1;
    q_set = -1;
    r_one = -1;
    s_same = -1;
    t_same = -1;
    x_five = -1;
    y_three = -1;
    item_seven = -1;
    member_nine = -1;
    mask_full = -1;
    list_seven = -1;
    list_three = -1;
    row_seven = -1;
    neighbour_seven = -1;
    cell_seven = -1;
    row_zero = -1;
    size_one = -1;
    x_one = -1;
    held_five = -1;
    clear_unkept = -1;

    calls = 0;
    q_set = 0;
    r_one = 0;
    s_same = 0;
    t_same = 0;
    x_five = 0;
    y_three = 0;
    item_seven = 0;
    member_nine = 0;
    mask_full = 0;
    list_seven = 0;
    list_three = 0;
    row_seven = 0;
    neighbour_seven = 0;
    cell_seven = 0;
    row_zero = 0;
    size_one = 0;
    x_one = 0;
    held_five = 0;
    clear_unkept = 0;
    c.off = 0;
    d.p = 5;
    d.p.rand_mode(0);
    for (int k = 0; k < 320; k++) begin
      calls += g.randomize();
      q_set += g.q;
      calls += d.randomize();
      if (d.r == 1) r_one++;
      if (d.s == 5) s_same++;
      if (d.t == 5) t_same++;
      calls += h.randomize();
      if (h.items[0] == 7) item_seven++;
      if (h.pair.b == 9) member_nine++;
      if (h.mask[2:0] == 3'b111) mask_full++;
      if (h.list[0] == 7) list_seven++;
      if (h.list.size() == 3) list_three++;
      if (h.rows[0][0] == 7) row_seven++;
      if (h.rows[1][0] == 7) neighbour_seven++;
      if (h.cells[3] == 7) cell_seven++;
      calls += e.randomize();
      if (e.grid[e.row].sum() with (int'(item)) == 0) row_zero++;
      if (e.lists[e.row].size() == 1) size_one++;
      if (e.items[e.row].x == 1) x_one++;
      calls += c.randomize();
      if (c.x == 5) held_five++;
      if (!c.g && c.y != 5) clear_unkept++;
      calls += w.randomize();
      if (w.x == 5) x_five++;
      if (w.y == 3) y_three++;
    end

    if (calls !== 1920) $fatal(1, "%0d of 1920 calls succeeded", calls);
    // c_1 names q alone, so it is kept and holds where p is 1.
    if (q_set !== 320) $fatal(1, "q was set %0d times in 320", q_set);
    // Each soft constraint naming p is discarded, so each variable it held
    // is uniform over 16 values: about 20 of 320, never all of them.
    if (r_one > 60) $fatal(1, "r was 1 %0d times in 320", r_one);
    if (s_same > 60) $fatal(1, "s was 5 %0d times in 320", s_same);
    if (t_same > 60) $fatal(1, "t was 5 %0d times in 320", t_same);
    // Each soft constraint of Wholes names a part of what a disable names
    // whole; the sum of three of mask's bits is 3 one time in eight, and a
    // size among three is 3 about a third of the time.
    if (item_seven > 60)
      $fatal(1, "items[0] was 7 %0d times in 320", item_seven);
    if (member_nine > 60)
      $fatal(1, "pair.b was 9 %0d times in 320", member_nine);
    if (mask_full > 100)
      $fatal(1, "mask's low bits were all set %0d times in 320", mask_full);
    if (list_seven > 60)
      $fatal(1, "list[0] was 7 %0d times in 320", list_seven);
    if (list_three > 200)
      $fatal(1, "list's size was 3 %0d times in 320", list_three);
    // Disabling rows[0] discards the soft constraint on its own element and
    // keeps the one on rows[1].
    if (row_seven > 60)
      $fatal(1, "rows[0][0] was 7 %0d times in 320", row_seven);
    if (neighbour_seven !== 320)
      $fatal(1, "rows[1][0] was 7 %0d times in 320", neighbour_seven);
    // The soft constraint on cells names cells[3], where the sum of picks
    // settles, so disabling cells[0] keeps it.
    if (cell_seven !== 320)
      $fatal(1, "cells[3] was 7 %0d times in 320", cell_seven);
    // Each soft constraint of Reached names row, where a part is reached, so
    // each is discarded: a row of three is all zero almost never, and a size
    // among three is 1 about a third of the time.
    if (row_zero > 60)
      $fatal(1, "the row summed to 0 %0d times in 320", row_zero);
    if (size_one > 200)
      $fatal(1, "the size was 1 %0d times in 320", size_one);
    if (x_one > 60) $fatal(1, "the item's x was 1 %0d times in 320", x_one);
    // Conditional's disable of x is under a condition that is false, so the
    // soft constraint on x holds; the one on y is discarded only where g is
    // set, so wherever g is clear y is 5.
    if (held_five !== 320) $fatal(1, "x was 5 %0d times in 320", held_five);
    if (clear_unkept !== 0)
      $fatal(1, "y was not 5 with g clear %0d times", clear_unkept);
    if (x_five > 60) $fatal(1, "x was 5 %0d times in 320", x_five);
    if (y_three !== 320) $fatal(1, "y was 3 %0d times in 320", y_three);
    $display("All checks passed");
  end
endmodule
