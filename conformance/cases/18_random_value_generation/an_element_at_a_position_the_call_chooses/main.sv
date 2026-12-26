// An element of an array may be constrained at an index the call itself
// chooses (LRM 18.4: the index expression may read random variables as any
// operand of a constraint may), and the constraint holds of the element at
// the index the answer takes, whatever the index held before the call. That
// is so for an array of every kind (LRM 7.4, 7.5, 7.8, 7.10), for the part a
// path reaches past the element -- a member, a property through a handle
// (LRM 18.5.8), a further select, a size, a reduction -- and wherever the
// constraint is written: a class's block, a call's inline constraints
// (LRM 18.7), `std::randomize` (LRM 18.12), and every constraint form. An
// index past the array reads the element type's default, or an associative
// array's own (LRM 7.4.5, 7.9.11), which an answer may take. A uniqueness
// constraint over a row names the row's leaf elements (LRM 18.5.4). A queue's
// index may count back from its last element (LRM 7.10.1). A position a
// function's argument reads -- an index, a part-select's bound, or one the
// value a method in it acts on is reached by -- is chosen before the call (LRM
// 18.5.11). An index the call does not choose, held by its mode (LRM 18.8),
// left out of the call's list (LRM 18.11) or read from a state variable, names
// the element it holds.
module Top;
  class Sub;
    rand bit [3:0] x;
  endclass

  class Item;
    rand bit [3:0] x;
    rand Sub sub;
    function new();
      sub = new;
    endfunction
  endclass

  class Holder;
    rand bit [3:0] arr[4];
  endclass

  typedef struct packed {
    bit [3:0] upper;
    bit [3:0] lower;
  } pair_t;

  // Fixed-size arrays in every direction, and a read past the end.
  class Fixed;
    rand bit [3:0] a[4];
    rand bit [1:0] k;
    rand bit [3:0] up[2:5];
    rand bit [3:0] down[5:2];
    rand int i;
    rand int j;
    rand bit [3:0] c[4];
    rand bit [2:0] m;
    constraint at_k { a[k] == 9; }
    constraint ranged {
      i inside {[2:5]};
      j inside {[2:5]};
      up[i] == 10;
      down[j] == 11;
    }
    constraint past_end {
      foreach (c[n]) c[n] != 0;
      c[m] == 0;
    }
  endclass

  // A row of a random array as a uniqueness constraint's item, at an index a
  // function returns before the call: the leaf elements of the row it holds
  // there.
  class PastRow;
    rand bit [3:0] rows[3][2];
    int at;
    constraint distinct { unique {rows[row()]}; }
    function int row();
      return at;
    endfunction
  endclass

  // Arrays whose size the call chooses, drawn before their elements (LRM 18.4).
  class Sized;
    rand bit [3:0] d[];
    rand bit [3:0] q[$];
    rand int i;
    rand int j;
    constraint c {
      d.size() == 5;
      q.size() == 3;
      i inside {[0:4]};
      j inside {[0:2]};
      d[i] == 9;
      q[j] == 10;
    }
  endclass

  // Arrays the call does not choose, read at the index it does.
  class State;
    int aa[int];
    bit [3:0] t[4];
    rand int key;
    rand bit [1:0] k;
    constraint c {
      aa[key] == 50;
      t[k] == 9;
    }
    function new();
      aa[1] = 10;
      aa[5] = 50;
      aa[9] = 90;
      t = '{1, 5, 9, 3};
    endfunction
  endclass

  // A long table the call does not choose.
  class Long;
    int entry[20000];
    rand bit [14:0] at;
    constraint c {
      at < 20000;
      entry[at] == 77;
    }
    function new();
      foreach (entry[n]) entry[n] = n % 1000;
    endfunction
  endclass

  // A key the array does not hold, read past its default.
  class Defaulted;
    int md[int];
    rand bit [2:0] key;
    constraint c { md[key] == 4; }
    function new();
      md = '{default: 4};
      md[1] = 1;
      md[2] = 2;
    endfunction
  endclass

  // Positions counted back from a queue's last element.
  class Ends;
    rand bit [3:0] q[$];
    rand bit [1:0] back;
    constraint c {
      q.size() == 3;
      back < 3;
      q[$] == 5;
      q[$ - 1] == 4;
      q[$ - back] == 7;
      soft q[$ - back] == 6;
    }
  endclass

  // The index of the string whose length a function's argument asks for is
  // chosen before the call, so the answer may leave the call's constraint
  // unsatisfied.
  class ByMethod;
    string names[3];
    rand bit [1:0] k;
    function int id(int v);
      return v;
    endfunction
    constraint c {
      k < 3;
      id(names[k].len()) >= 2;
    }
    function new();
      names = '{"a", "bb", "ccc"};
    endfunction
  endclass

  // A position a function's argument is reached at, chosen before the call. A
  // handle at a position no answer takes may be null.
  class ByArgument;
    Item items[4];
    rand bit [1:0] at;
    function int id(int v);
      return v;
    endfunction
    constraint c {
      at != 2;
      id(items[at].x) == at;
    }
    function new();
      foreach (items[n])
        if (n != 2) begin
          items[n] = new;
          items[n].x = n;
        end
    endfunction
  endclass

  // A part-select's bound a function's argument reads, chosen before the call,
  // and one a `foreach` reads beside the index it binds.
  class ByPartSelect;
    bit [7:0] t;
    rand bit [2:0] j;
    rand bit [3:0] y;
    rand bit [1:0] a[4];
    function int id(int v);
      return v;
    endfunction
    constraint c {
      j == 3;
      y == id(t[j +: 4]);
      foreach (a[n]) a[n] == n[j - 2 +: 2];
    }
    function new();
      t = 8'hA5;
    endfunction
  endclass

  // Paths past the element: a property through a handle, two handles deep,
  // an array through a handle, a member and bits of a packed element.
  class Paths;
    rand Item items[4];
    rand int k;
    rand int j;
    rand Holder h;
    rand bit [1:0] at;
    rand pair_t pairs[4];
    rand bit [1:0] p;
    constraint c {
      k inside {[0:3]};
      j inside {[0:3]};
      items[k].x == 9;
      items[j].sub.x == 10;
      h.arr[at] == 11;
      pairs[p].upper == 5;
      pairs[p].lower[1:0] == 2'b11;
    }
    function new();
      foreach (items[n]) items[n] = new;
      h = new;
    endfunction
  endclass

  // Two chosen selects, a size and a reduction of a chosen element.
  class Nested;
    rand bit [3:0] m[3][4];
    rand bit [1:0] r;
    rand bit [1:0] c;
    rand bit [3:0] rows[3][];
    rand bit [1:0] k;
    rand bit [3:0] pairs[3][2];
    rand bit [1:0] s;
    constraint grid {
      r < 3;
      m[r][c] == 9;
    }
    constraint sized {
      k < 3;
      foreach (rows[n]) rows[n].size() inside {[1:3]};
      rows[k].size() == 3;
      foreach (rows[n]) n != k -> rows[n].size() == 1;
    }
    constraint reduced {
      s < 3;
      pairs[s].sum() with (int'(item)) == 20;
    }
  endclass

  // Positions an index expression computes, signed and offset.
  class Positions;
    rand bit [3:0] e[4];
    rand bit [1:0] k;
    rand bit [3:0] s[-2:1];
    rand byte b;
    constraint c {
      k < 3;
      e[k + 1] == 9;
      b inside {[-2:1]};
      s[b] == 10;
    }
  endclass

  // Every constraint form.
  class Forms;
    rand bit [3:0] a[4];
    rand bit [1:0] k;
    rand bit [3:0] in_set[4];
    rand bit [1:0] i;
    rand bit [1:0] u[4];
    rand bit [1:0] w;
    rand bit [3:0] implied[4];
    rand bit [1:0] g;
    rand bit [3:0] softly[4];
    rand bit [1:0] f;
    rand bit [1:0] picks[3];
    bit [3:0] weights[4];
    rand bit [1:0] sums[3];
    constraint distributed { a[k] dist {9 := 1}; }
    constraint member { in_set[i] inside {[12:14]}; }
    constraint distinct {
      foreach (u[n]) u[n] == n;
      unique {u[w], u[0]};
    }
    constraint implication { g > 1 -> implied[g] == 9; }
    constraint preferred { soft softly[f] == 3; }
    constraint each { foreach (picks[n]) weights[picks[n]] == n + 1; }
    constraint reduction { sums.sum() with (int'(weights[item])) == 6; }
    function new();
      weights = '{1, 2, 3, 4};
    endfunction
  endclass

  // An index the call does not choose.
  class Held;
    rand bit [3:0] a[4];
    rand bit [1:0] k;
    rand bit [3:0] b[4];
    int at;
    constraint c {
      a[k] == 9;
      b[at] == 10;
    }
  endclass

  int answered;

  initial begin
    Fixed fixed;
    PastRow past_row;
    Sized sized;
    State state;
    Long long_table;
    Defaulted defaulted;
    Ends ends;
    ByMethod by_method;
    ByArgument by_argument;
    ByPartSelect by_part_select;
    Paths paths;
    Nested nested;
    Positions positions;
    Forms forms;
    Held held;
    bit [3:0] scope_t[4];
    bit [1:0] scope_k;
    bit [1:0] picked;
    int total;
    fixed = new;
    past_row = new;
    sized = new;
    state = new;
    defaulted = new;
    ends = new;
    by_method = new;
    by_argument = new;
    by_part_select = new;
    paths = new;
    nested = new;
    positions = new;
    forms = new;
    held = new;
    long_table = new;

    answered = long_table.randomize();
    if (answered !== 1) $fatal(1, "a long table's call answered %0d", answered);
    if (long_table.at >= 20000 || long_table.entry[long_table.at] !== 77)
      $fatal(1, "a long table's index is %0d", long_table.at);

    for (int n = 0; n < 20; n++) begin
      fixed.a = '{default: 0};
      fixed.k = 0;
      fixed.up = '{default: 0};
      fixed.down = '{default: 0};
      fixed.c = '{default: 0};
      fixed.m = 0;
      answered = fixed.randomize();
      if (answered !== 1) $fatal(1, "a fixed array's call answered %0d", answered);
      if (fixed.a[fixed.k] !== 9)
        $fatal(1, "a[%0d] holds %0d", fixed.k, fixed.a[fixed.k]);
      if (fixed.up[fixed.i] !== 10)
        $fatal(1, "an ascending range's element %0d holds %0d", fixed.i,
               fixed.up[fixed.i]);
      if (fixed.down[fixed.j] !== 11)
        $fatal(1, "a descending range's element %0d holds %0d", fixed.j,
               fixed.down[fixed.j]);
      if (fixed.m < 4) $fatal(1, "a read past the end chose position %0d", fixed.m);

      past_row.at = 1;
      answered = past_row.randomize();
      if (answered !== 1) $fatal(1, "a row's uniqueness answered %0d", answered);
      if (past_row.rows[1][0] === past_row.rows[1][1])
        $fatal(1, "row 1 holds %0d twice", past_row.rows[1][0]);

      sized.d = {};
      sized.q = {};
      answered = sized.randomize();
      if (answered !== 1) $fatal(1, "a sized array's call answered %0d", answered);
      if (sized.d.size() !== 5 || sized.d[sized.i] !== 9)
        $fatal(1, "a dynamic array's element %0d holds %0d", sized.i,
               sized.d[sized.i]);
      if (sized.q.size() !== 3 || sized.q[sized.j] !== 10)
        $fatal(1, "a queue's element %0d holds %0d", sized.j, sized.q[sized.j]);

      state.key = 0;
      state.k = 0;
      answered = state.randomize();
      if (answered !== 1) $fatal(1, "a state array's call answered %0d", answered);
      if (state.key !== 5) $fatal(1, "an associative array's key is %0d", state.key);
      if (state.k !== 2) $fatal(1, "a state array's index is %0d", state.k);

      answered = defaulted.randomize();
      if (answered !== 1) $fatal(1, "a defaulted array's call answered %0d", answered);
      if (defaulted.key === 1 || defaulted.key === 2)
        $fatal(1, "a defaulted array's key is %0d", defaulted.key);
      if (defaulted.md.size() !== 2)
        $fatal(1, "the defaulted array holds %0d entries", defaulted.md.size());

      ends.q = {};
      ends.back = 0;
      answered = ends.randomize();
      if (answered !== 1) $fatal(1, "a queue's last index's call answered %0d", answered);
      if (ends.q.size() !== 3 || ends.q[2] !== 5 || ends.q[1] !== 4)
        $fatal(1, "the queue counted back holds %p", ends.q);
      if (ends.back !== 2 || ends.q[0] !== 7)
        $fatal(1, "q[$ - %0d] holds %0d", ends.back, ends.q[2 - ends.back]);

      by_method.k = 1;
      answered = by_method.randomize();
      if (answered === 1 && by_method.names[by_method.k].len() < 2)
        $fatal(1, "a method's value was read at %0d", by_method.k);

      by_argument.at = 0;
      answered = by_argument.randomize();
      if (answered !== 1) $fatal(1, "a function argument's call answered %0d", answered);
      if (by_argument.at === 2) $fatal(1, "a function argument's position is 2");

      by_part_select.j = 0;
      answered = by_part_select.randomize();
      if (answered !== 1) $fatal(1, "a part-select's call answered %0d", answered);
      if (by_part_select.y !== 4)
        $fatal(1, "t[%0d +: 4] was read as %0d", by_part_select.j, by_part_select.y);
      foreach (by_part_select.a[e])
        if (by_part_select.a[e] !== e[2:1])
          $fatal(1, "a foreach's part-select gave %0d at %0d", by_part_select.a[e], e);

      foreach (paths.items[e]) begin
        paths.items[e].x = 0;
        paths.items[e].sub.x = 0;
      end
      paths.k = 0;
      paths.j = 0;
      paths.h.arr = '{default: 0};
      paths.at = 0;
      paths.pairs = '{default: 0};
      paths.p = 0;
      answered = paths.randomize();
      if (answered !== 1) $fatal(1, "a path's call answered %0d", answered);
      if (paths.items[paths.k].x !== 9)
        $fatal(1, "items[%0d].x holds %0d", paths.k, paths.items[paths.k].x);
      if (paths.items[paths.j].sub.x !== 10)
        $fatal(1, "items[%0d].sub.x holds %0d", paths.j,
               paths.items[paths.j].sub.x);
      if (paths.h.arr[paths.at] !== 11)
        $fatal(1, "h.arr[%0d] holds %0d", paths.at, paths.h.arr[paths.at]);
      if (paths.pairs[paths.p].upper !== 5 || paths.pairs[paths.p].lower[1:0] !== 2'b11)
        $fatal(1, "pairs[%0d] holds %h", paths.p, paths.pairs[paths.p]);

      nested.m = '{default: '{default: 0}};
      nested.r = 0;
      nested.c = 0;
      nested.pairs = '{default: '{default: 0}};
      nested.s = 0;
      answered = nested.randomize();
      if (answered !== 1) $fatal(1, "a nested call answered %0d", answered);
      if (nested.m[nested.r][nested.c] !== 9)
        $fatal(1, "m[%0d][%0d] holds %0d", nested.r, nested.c,
               nested.m[nested.r][nested.c]);
      if (nested.rows[nested.k].size() !== 3)
        $fatal(1, "rows[%0d] holds %0d elements", nested.k,
               nested.rows[nested.k].size());
      foreach (nested.rows[e])
        if (e != nested.k && nested.rows[e].size() !== 1)
          $fatal(1, "rows[%0d] holds %0d elements", e, nested.rows[e].size());
      if (nested.pairs[nested.s][0] + nested.pairs[nested.s][1] !== 20)
        $fatal(1, "pairs[%0d] sums to %0d", nested.s,
               nested.pairs[nested.s][0] + nested.pairs[nested.s][1]);

      positions.e = '{default: 0};
      positions.k = 0;
      positions.s = '{default: 0};
      positions.b = 0;
      answered = positions.randomize();
      if (answered !== 1) $fatal(1, "a computed index's call answered %0d", answered);
      if (positions.e[positions.k + 1] !== 9)
        $fatal(1, "e[%0d + 1] holds %0d", positions.k,
               positions.e[positions.k + 1]);
      if (positions.s[positions.b] !== 10)
        $fatal(1, "s[%0d] holds %0d", positions.b, positions.s[positions.b]);

      forms.a = '{default: 0};
      forms.in_set = '{default: 0};
      forms.implied = '{default: 0};
      forms.softly = '{default: 0};
      forms.picks = '{default: 3};
      forms.sums = '{default: 3};
      answered = forms.randomize();
      if (answered !== 1) $fatal(1, "a form's call answered %0d", answered);
      if (forms.a[forms.k] !== 9)
        $fatal(1, "a distribution left a[%0d] at %0d", forms.k, forms.a[forms.k]);
      if (!(forms.in_set[forms.i] inside {[12:14]}))
        $fatal(1, "a set membership left element %0d at %0d", forms.i,
               forms.in_set[forms.i]);
      if (forms.w === 0) $fatal(1, "a uniqueness constraint chose position 0");
      if (forms.g > 1 && forms.implied[forms.g] !== 9)
        $fatal(1, "an implication left element %0d at %0d", forms.g,
               forms.implied[forms.g]);
      if (forms.softly[forms.f] !== 3)
        $fatal(1, "a soft constraint left element %0d at %0d", forms.f,
               forms.softly[forms.f]);
      foreach (forms.picks[e])
        if (forms.picks[e] !== e)
          $fatal(1, "a foreach picked %0d at %0d", forms.picks[e], e);
      total = 0;
      foreach (forms.sums[e]) total += forms.weights[forms.sums[e]];
      if (total !== 6) $fatal(1, "a reduction's with clause summed to %0d", total);

      held.a = '{default: 0};
      held.b = '{default: 0};
      held.k = 3;
      held.k.rand_mode(0);
      held.at = 2;
      answered = held.randomize();
      if (answered !== 1) $fatal(1, "a held index's call answered %0d", answered);
      if (held.k !== 3) $fatal(1, "a held index moved to %0d", held.k);
      if (held.a[3] !== 9) $fatal(1, "a[3] holds %0d under a held index", held.a[3]);
      if (held.b[2] !== 10) $fatal(1, "b[2] holds %0d under a state index", held.b[2]);
      held.k.rand_mode(1);
      held.a = '{default: 0};
      held.k = 1;
      answered = held.randomize(a, b);
      if (answered !== 1) $fatal(1, "a listing call answered %0d", answered);
      if (held.k !== 1) $fatal(1, "an index left out of the list moved to %0d", held.k);
      if (held.a[1] !== 9) $fatal(1, "a[1] holds %0d under a listing", held.a[1]);

      foreach (paths.items[e]) paths.items[e].x = 0;
      answered = paths.randomize() with { items[j].x == 12; j != k; };
      if (answered !== 1) $fatal(1, "an inline constraint's call answered %0d", answered);
      if (paths.j === paths.k || paths.items[paths.j].x !== 12)
        $fatal(1, "an inline constraint left items[%0d].x at %0d", paths.j,
               paths.items[paths.j].x);

      scope_t = '{3, 7, 7, 1};
      scope_k = 0;
      answered = std::randomize(scope_k) with { scope_t[scope_k] == 7; };
      if (answered !== 1) $fatal(1, "std::randomize answered %0d", answered);
      if (scope_t[scope_k] !== 7)
        $fatal(1, "std::randomize chose position %0d", scope_k);
    end
    $display("All checks passed");
  end
endmodule
