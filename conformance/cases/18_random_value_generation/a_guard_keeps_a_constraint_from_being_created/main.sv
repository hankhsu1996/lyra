// A guard -- the condition of an implication or of an `if` -- over constants,
// state variables and handle comparisons is evaluated before the constraints
// are solved, and where it is false the constraint under it is eliminated and
// can generate no error, so a constraint it guards may reach a member through
// a handle that is null (LRM 18.5.12). Each subexpression of a guard is false,
// true, an evaluation error or random, and Figure 18-3 combines them: a false
// operand of `&&` and a true operand of `||` decide the guard whatever an
// operand that cannot be evaluated would give, and a guard reading a random
// variable makes the constraint under it conditional on that variable. An
// `else` holds where its guard is false, guards nest, and an inline constraint
// guards as a class's own does (LRM 18.7, 18.12). Inside a `foreach`, the loop
// variables and the size of the array iterated are state (LRM 18.5.7.1), so a
// guard on them keeps the body from reading past the array. An element an
// array holds once its size is chosen is read after that size is (LRM
// 18.5.7.1), and one whose mode is off keeps its value (LRM 18.4, 18.8), so a
// guard it makes false is false beside an operand that cannot be evaluated.
module Top;
  class Item;
    rand bit [3:0] x;
  endclass

  class GuardedByState;
    rand Item h;
    int n = 0;
    rand bit [3:0] y;
    constraint c { if (n > 0) h.x == 1; y == 2; }
  endclass

  class GuardedByHandle;
    rand Item h;
    rand bit [3:0] y;
    constraint c { if (h != null) h.x == 1; else y == 2; }
  endclass

  class Implied;
    rand Item h;
    Item other;
    rand bit [3:0] y;
    constraint c {
      (h != null) -> h.x == 3;
      (h == other && other != null) -> y == 4;
      if (other != null) { if (other.x > 8) y == 5; }
    }
  endclass

  class Node;
    rand int n;
    rand Node next;
    constraint sort { if (next != null) n < next.n; }
  endclass

  class D;
    int x;
  endclass

  // LRM 18.5.12, Example 1.
  class Either;
    rand int x, y;
    D a, b;
    constraint c1 { (x < y || a.x > b.x || a.x == 5) -> x + y == 10; }
  endclass

  // LRM 18.5.12, Example 2.
  class Both;
    rand int x, y;
    D a, b;
    constraint c1 { (x < y && a.x > b.x && a.x == 5) -> x + y == 10; }
  endclass

  // LRM 18.5.12, Example 3.
  class Nested;
    rand int x, y;
    D a, b;
    constraint c1 { (x < y && (a.x > b.x || a.x == 5)) -> x + y == 10; }
  endclass

  class Sorted;
    rand bit [7:0] a[];
    rand bit [7:0] f[4];
    constraint sized { a.size() == 5; }
    constraint ascending {
      foreach (a[k]) (k < a.size() - 1) -> a[k + 1] > a[k];
      foreach (f[k]) if (k < $size(f) - 1) f[k + 1] > f[k];
    }
  endclass

  class Inline;
    Item h;
    int n = 0;
    rand bit [3:0] y;
  endclass

  class Resized;
    rand bit [3:0] q[];
    rand bit [3:0] y;
    D a;
    constraint c {
      q.size() == 1;
      if (a.x == 1 && q[0] == 5) y == 1;
      y == 2;
    }
  endclass

  // The first element is 3 and the second is chosen, so the first alone
  // decides each guard, whatever computes from it.
  class ResizedComputed;
    rand bit [3:0] q[];
    rand bit [3:0] y, z, w;
    D a;
    constraint c {
      q.size() == 2;
      if (q[0] + 4'd1 == 4'd5 && a.x == 1) y == 1; else y == 2;
      if (a.x == 1 || q[0] * 4'd3 == 4'd9) z == 3; else z == 1;
      if ((q[1] < 9 && q[0] > 4) && a.x == 1) w == 1; else w == 4;
    }
  endclass

  initial begin
    GuardedByState s;
    GuardedByHandle g;
    Implied im;
    Node first;
    Either e;
    Both b;
    Nested ne;
    Sorted so;
    Inline il;
    Resized rs;
    ResizedComputed rc;
    Item absent;
    bit [3:0] v;
    int answered;

    s = new;
    answered = s.randomize();
    if (answered !== 1) $fatal(1, "a guard by state: randomize answered %0d", answered);
    if (s.y !== 2) $fatal(1, "a guard by state: y is %0d", s.y);

    g = new;
    answered = g.randomize();
    if (answered !== 1) $fatal(1, "a guard on a null handle: randomize answered %0d", answered);
    if (g.y !== 2) $fatal(1, "a guard on a null handle: the else held y at %0d", g.y);
    g.h = new;
    g.y = 9;
    answered = g.randomize();
    if (answered !== 1) $fatal(1, "a guard on a handle: randomize answered %0d", answered);
    if (g.h.x !== 1) $fatal(1, "a guard on a handle: h.x is %0d", g.h.x);

    im = new;
    answered = im.randomize();
    if (answered !== 1) $fatal(1, "an implication: randomize answered %0d", answered);
    im.h = new;
    im.other = im.h;
    im.h.x.rand_mode(0);
    im.h.x = 3;
    answered = im.randomize();
    if (answered !== 1) $fatal(1, "two handles compared: randomize answered %0d", answered);
    if (im.y !== 4) $fatal(1, "two handles compared: y is %0d", im.y);

    first = new;
    first.next = new;
    first.next.next = new;
    answered = first.randomize();
    if (answered !== 1) $fatal(1, "a sorted list: randomize answered %0d", answered);
    if (!(first.n < first.next.n && first.next.n < first.next.next.n))
      $fatal(1, "the list is not sorted: %0d %0d %0d", first.n, first.next.n,
             first.next.next.n);

    e = new;
    e.a = new;
    e.a.x = 5;
    answered = e.randomize();
    if (answered !== 1) $fatal(1, "Example 1, case 1: randomize answered %0d", answered);
    if (e.x + e.y !== 10) $fatal(1, "Example 1, case 1: x + y is %0d", e.x + e.y);
    e.b = new;
    e.a.x = 10;
    e.b.x = 20;
    answered = e.randomize();
    if (answered !== 1) $fatal(1, "Example 1, case 3: randomize answered %0d", answered);
    if (e.x < e.y && e.x + e.y !== 10)
      $fatal(1, "Example 1, case 3: x %0d and y %0d", e.x, e.y);

    b = new;
    b.a = new;
    b.a.x = 6;
    answered = b.randomize();
    if (answered !== 1) $fatal(1, "Example 2, case 1: randomize answered %0d", answered);
    b.b = new;
    b.a.x = 5;
    b.b.x = 2;
    answered = b.randomize();
    if (answered !== 1) $fatal(1, "Example 2, case 3: randomize answered %0d", answered);
    if (b.x < b.y && b.x + b.y !== 10)
      $fatal(1, "Example 2, case 3: x %0d and y %0d", b.x, b.y);

    ne = new;
    ne.a = new;
    ne.a.x = 5;
    answered = ne.randomize();
    if (answered !== 1) $fatal(1, "Example 3, case 1: randomize answered %0d", answered);
    if (ne.x < ne.y && ne.x + ne.y !== 10)
      $fatal(1, "Example 3, case 1: x %0d and y %0d", ne.x, ne.y);

    so = new;
    answered = so.randomize();
    if (answered !== 1) $fatal(1, "a guarded foreach: randomize answered %0d", answered);
    if (so.a.size() !== 5) $fatal(1, "a guarded foreach: the array holds %0d", so.a.size());
    for (int k = 0; k < 4; k++) begin
      if (!(so.a[k + 1] > so.a[k])) $fatal(1, "a[%0d] is not below a[%0d]", k, k + 1);
    end
    for (int k = 0; k < 3; k++) begin
      if (!(so.f[k + 1] > so.f[k])) $fatal(1, "f[%0d] is not below f[%0d]", k, k + 1);
    end

    il = new;
    answered = il.randomize() with { if (n > 0) h.x == 1; y == 6; };
    if (answered !== 1) $fatal(1, "an inline guard: randomize answered %0d", answered);
    if (il.y !== 6) $fatal(1, "an inline guard: y is %0d", il.y);
    answered = std::randomize(v) with { if (absent != null) v == absent.x; else v == 7; };
    if (answered !== 1) $fatal(1, "a scope's guard: randomize answered %0d", answered);
    if (v !== 7) $fatal(1, "a scope's guard: v is %0d", v);

    rs = new;
    rs.q = new[1];
    rs.q[0] = 3;
    rs.q[0].rand_mode(0);
    answered = rs.randomize();
    if (answered !== 1) $fatal(1, "a guard over a resized array: randomize answered %0d", answered);
    if (rs.y !== 2) $fatal(1, "a guard over a resized array: y is %0d", rs.y);
    if (rs.q.size() !== 1 || rs.q[0] !== 3)
      $fatal(1, "a guard over a resized array: the array is %p", rs.q);

    rc = new;
    rc.q = new[1];
    rc.q[0] = 3;
    rc.q[0].rand_mode(0);
    answered = rc.randomize();
    if (answered !== 1) $fatal(1, "a guard computing from an element: randomize answered %0d", answered);
    if (rc.y !== 2 || rc.z !== 3 || rc.w !== 4)
      $fatal(1, "a guard computing from an element: %0d, %0d and %0d", rc.y, rc.z, rc.w);
    if (rc.q.size() !== 2 || rc.q[0] !== 3)
      $fatal(1, "a guard computing from an element: the array is %p", rc.q);

    $display("All checks passed");
  end
endmodule
