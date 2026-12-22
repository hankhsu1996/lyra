// A `foreach` constraint over an array reached at a position a random variable
// decides iterates the array at the position the answer takes (LRM 18.5.7),
// whatever the variable held before the call: one whose size its declaration
// fixes, one whose size the running program holds, each array of several on the
// way to it, and the array a `default:` clause gives for a key an associative
// array does not hold (LRM 7.9.11). A position holding no object has no array,
// and is reached by no answer that takes another position.
class Fixed;
  rand bit [1:0] i;
  rand bit [3:0] rows[2][3];

  // An element past the outer array reads 0 (LRM 7.4.5), which the last index
  // of the body forbids, so no answer takes such a position.
  constraint c { foreach (rows[i][j]) rows[i][j] == j + 1; }
endclass

class Item;
  rand bit [3:0] listed[];
  rand bit [3:0] pair[2];

  function new(int size);
    listed = new[size];
  endfunction
endclass

class Held;
  rand bit [1:0] i;
  rand bit apply;
  rand Item items[3];

  function new();
    items[1] = new(2);
    items[2] = new(4);
  endfunction

  constraint sizes { items[1].listed.size() == 2; items[2].listed.size() == 4; }
  constraint present { i inside {1, 2}; }
  constraint c {
    apply -> foreach (items[i].listed[j]) items[i].listed[j] == j + 1;
    apply -> foreach (items[i].pair[j]) items[i].pair[j] == j + 7;
  }
endclass

class Middle;
  rand Item inner[2];
endclass

// Two positions on the way, and an iteration within another, each over arrays
// no two of which are of one size.
class Nested;
  rand bit i;
  rand bit k;
  rand Middle outer[2];
  rand Item first[2];
  rand Item second[2];

  function new();
    foreach (outer[p]) begin
      outer[p] = new;
      foreach (outer[p].inner[q]) outer[p].inner[q] = new(1 + 2 * p + q);
      first[p] = new(2 + p);
      second[p] = new(1 + p);
    end
  endfunction

  function bit flipped(bit v);
    return !v;
  endfunction

  constraint two { foreach (outer[i].inner[k].listed[j])
                     outer[i].inner[k].listed[j] == {i, k} + j; }
  constraint one_in_another {
    foreach (first[i].listed[j]) foreach (second[flipped(k)].listed[m])
      second[flipped(k)].listed[m] > first[i].listed[j];
  }
endclass

class Open;
  rand bit [1:0] i;
  rand bit [3:0] rows[][];

  constraint sizes {
    rows.size() == 3;
    foreach (rows[n]) rows[n].size() == n + 1;
    i < 3;
  }
  constraint c { foreach (rows[i][j]) rows[i][j] == j + 5; }
endclass

class Keyed;
  rand bit [1:0] k;
  rand bit [3:0] x;
  rand bit [3:0] y;
  rand bit [3:0] z;
  bit [3:0] excluded[bit [1:0]][];
  bit [3:0] beside[bit [1:0]][];

  function new();
    excluded = '{0: '{1, 2}, default: '{3, 4, 5}};
    beside = '{0: '{6, 7}, default: '{8, 9, 10}};
  endfunction

  constraint c {
    foreach (excluded[k][j]) { x != excluded[k][j]; y != beside[k][j]; }
    foreach (excluded[k][j]) foreach (beside[k][m])
      z != excluded[k][j] + beside[k][m];
  }
endclass

// Every key the index can take is held, so no answer takes one that is not.
class Whole;
  rand bit signed [1:0] k;
  rand bit [3:0] x;
  bit [3:0] excluded[bit signed [1:0]][];

  function new();
    for (int n = -2; n < 2; n++) excluded[n] = '{n + 2, n + 6};
  endfunction

  constraint c { foreach (excluded[k][j]) x != excluded[k][j]; }
endclass

// A key naming no object names no array, and only an answer taking such a key
// reads through the handle (LRM 8.4).
class Boxed;
  rand bit [1:0] k;
  rand Item items[bit [1:0]];

  function new();
    items[1] = new(2);
    items[2] = new(3);
  endfunction

  constraint sizes { items[1].listed.size() == 2; items[2].listed.size() == 3; }
  constraint present { k inside {1, 2}; }
  constraint c { foreach (items[k].listed[j]) items[k].listed[j] == j + k; }
endclass

module Top;
  int fixed_failed = -1;
  int fixed_wrong = -1;
  int held_failed = -1;
  int held_wrong = -1;
  int nested_failed = -1;
  int nested_wrong = -1;
  int open_failed = -1;
  int open_wrong = -1;
  int keyed_failed = -1;
  int keyed_wrong = -1;
  int whole_failed = -1;
  int whole_wrong = -1;
  int boxed_failed = -1;
  int boxed_wrong = -1;

  initial begin
    Fixed fi;
    Held he;
    Nested ne;
    Open op;
    Keyed ke;
    Whole wh;
    Boxed bo;
    fi = new;
    he = new;
    ne = new;
    op = new;
    ke = new;
    wh = new;
    bo = new;

    fixed_failed = 0;
    fixed_wrong = 0;
    repeat (40) begin
      if (fi.randomize() !== 1) fixed_failed++;
      else if (fi.i > 1) fixed_wrong++;
      else
        foreach (fi.rows[, j])
          if (fi.rows[fi.i][j] !== j + 1) fixed_wrong++;
    end

    held_failed = 0;
    held_wrong = 0;
    for (int n = 0; n < 40; n++) begin
      he.i = 0;
      if (he.randomize() with { i == 1 + (n % 2); apply == n / 20; } !== 1)
        held_failed++;
      else if (he.apply) begin
        foreach (he.items[he.i].listed[j])
          if (he.items[he.i].listed[j] !== j + 1) held_wrong++;
        foreach (he.items[he.i].pair[j])
          if (he.items[he.i].pair[j] !== j + 7) held_wrong++;
      end
    end

    nested_failed = 0;
    nested_wrong = 0;
    for (int n = 0; n < 40; n++) begin
      // `k` is an argument, so it is chosen before `i`, and only a constraint
      // naming it alone bears on it then (LRM 18.5.11).
      if (ne.randomize() with { i == n[1]; k == n[0]; } !== 1) nested_failed++;
      else begin
        foreach (ne.outer[ne.i].inner[ne.k].listed[j])
          if (ne.outer[ne.i].inner[ne.k].listed[j] !== {ne.i, ne.k} + j)
            nested_wrong++;
        foreach (ne.first[ne.i].listed[j])
          foreach (ne.second[!ne.k].listed[m])
            if (ne.second[!ne.k].listed[m] <= ne.first[ne.i].listed[j])
              nested_wrong++;
      end
    end

    open_failed = 0;
    open_wrong = 0;
    for (int n = 0; n < 21; n++) begin
      if (op.randomize() with { i == n % 3; } !== 1) open_failed++;
      else begin
        if (op.rows.size() !== 3 || op.rows[op.i].size() !== op.i + 1)
          open_wrong++;
        foreach (op.rows[op.i][j])
          if (op.rows[op.i][j] !== j + 5) open_wrong++;
      end
    end

    keyed_failed = 0;
    keyed_wrong = 0;
    for (int n = 0; n < 100; n++) begin
      ke.k = n;
      if (ke.randomize() with { k == 2'(n / 25); } !== 1) keyed_failed++;
      else if (ke.k == 0 ? ke.x inside {1, 2} || ke.y inside {6, 7} ||
                               ke.z inside {[7:9]}
                         : ke.x inside {[3:5]} || ke.y inside {[8:10]} ||
                               ke.z inside {[11:15]})
        keyed_wrong++;
    end
    // Reading a key the arrays do not hold adds none (LRM 7.8.7).
    if (ke.excluded.size() !== 1 || ke.beside.size() !== 1) keyed_wrong++;

    whole_failed = 0;
    whole_wrong = 0;
    for (int n = 0; n < 80; n++) begin
      if (wh.randomize() with { k == 2'(n / 20); } !== 1) whole_failed++;
      else if (wh.x inside {4'(wh.k + 2), 4'(wh.k + 6)}) whole_wrong++;
    end

    boxed_failed = 0;
    boxed_wrong = 0;
    for (int n = 0; n < 20; n++) begin
      if (bo.randomize() with { k == 1 + (n % 2); } !== 1) boxed_failed++;
      else
        foreach (bo.items[bo.k].listed[j])
          if (bo.items[bo.k].listed[j] !== j + bo.k) boxed_wrong++;
    end
    if (bo.items.size() !== 2) boxed_wrong++;
  end

  final begin
    if (fixed_failed !== 0 || fixed_wrong !== 0)
      $fatal(1, "an array of a fixed size: %0d failed, %0d broke it",
             fixed_failed, fixed_wrong);
    if (held_failed !== 0 || held_wrong !== 0)
      $fatal(1, "an array of an object: %0d failed, %0d broke it", held_failed,
             held_wrong);
    if (nested_failed !== 0 || nested_wrong !== 0)
      $fatal(1, "two positions on the way: %0d failed, %0d broke it",
             nested_failed, nested_wrong);
    if (open_failed !== 0 || open_wrong !== 0)
      $fatal(1, "an array whose size is chosen: %0d failed, %0d broke it",
             open_failed, open_wrong);
    if (keyed_failed !== 0 || keyed_wrong !== 0)
      $fatal(1, "a key with a default: %0d failed, %0d broke it", keyed_failed,
             keyed_wrong);
    if (whole_failed !== 0 || whole_wrong !== 0)
      $fatal(1, "an array holding every key: %0d failed, %0d broke it",
             whole_failed, whole_wrong);
    if (boxed_failed !== 0 || boxed_wrong !== 0)
      $fatal(1, "an array of an object a key names: %0d failed, %0d broke it",
             boxed_failed, boxed_wrong);
    $display("All checks passed");
  end
endmodule
