// A structure declared random is random as its members declared rand or randc
// are (LRM 18.4), wherever it lies: an element of a fixed-size array, a dynamic
// array, a queue or an associative array, or a member of another structure. A
// member declared without a qualifier is never chosen, one of an enumerated
// type takes one of its members (LRM 18.5), a cyclic one runs its own cycle in
// every element (LRM 18.4.2), a dynamic array member takes the size its
// constraints choose, and the object a random handle member names joins the
// call (LRM 18.5.8). rand_mode() names a member of one element, one whole
// element, or a member of a structure within one (LRM 18.8). A call listing an
// array of structures, or a structure holding a handle, chooses those same
// members (LRM 18.11, 18.12), and a call that fails leaves every member as it
// was (LRM 18.6.1).
module Top;
  typedef enum bit [1:0] {LOW, MID, HIGH} level_t;

  class Item;
    rand bit [7:0] v;
    constraint fixed { v == 42; }
  endclass

  typedef struct {
    rand bit [7:0] x;
    randc bit [1:0] c;
    bit [7:0] plain;
    rand level_t level;
  } cell_t;

  typedef struct {
    rand cell_t inner;
    rand bit [3:0] row[3];
  } nest_t;

  typedef struct {
    rand Item item;
    rand bit [7:0] tag;
    rand bit [7:0] d[];
  } holder_t;

  class Grid;
    rand cell_t fixed_cells[2];
    rand cell_t dyn_cells[];
    rand cell_t q_cells[$];
    rand cell_t keyed[int];
    rand nest_t nests[2];
    rand holder_t holders[2];
    holder_t lone;
    constraint sizes {
      dyn_cells.size() == 3;
      q_cells.size() == 2;
    }
    constraint members {
      foreach (fixed_cells[i]) fixed_cells[i].x == 10 + i;
      foreach (dyn_cells[i]) dyn_cells[i].x == 20 + i;
      foreach (q_cells[i]) q_cells[i].x == 30 + i;
      foreach (keyed[k]) keyed[k].x == 40 + k;
      foreach (nests[i]) {
        nests[i].inner.x == 50 + i;
        foreach (nests[i].row[j]) nests[i].row[j] == j + 1;
      }
      foreach (holders[i]) {
        holders[i].tag == 60 + i;
        holders[i].d.size() == 2 + i;
      }
    }
    function new();
      foreach (fixed_cells[i]) fixed_cells[i].plain = 99;
      foreach (holders[i]) holders[i].item = new;
      lone.item = new;
      keyed[2].plain = 99;
      keyed[5].plain = 99;
    endfunction
  endclass

  cell_t scope_cells[2];

  function automatic bit cell_holds(cell_t held, int x);
    return held.x == x && held.level != 2'b11;
  endfunction

  initial begin
    Grid g;
    bit [3:0] seen_first;
    bit [3:0] seen_last;
    int ok;

    g = new;
    seen_first = 0;
    seen_last = 0;
    for (int call = 0; call < 4; call++) begin
      if (g.randomize() !== 1) $fatal(1, "call %0d failed", call);
      seen_first[g.fixed_cells[0].c] = 1;
      seen_last[g.dyn_cells[2].c] = 1;
    end
    if (seen_first !== 4'b1111 || seen_last !== 4'b1111)
      $fatal(1, "a cyclic member repeated a value: %b %b", seen_first, seen_last);
    foreach (g.fixed_cells[i]) begin
      if (!cell_holds(g.fixed_cells[i], 10 + i))
        $fatal(1, "fixed_cells[%0d] missed its constraint", i);
      if (g.fixed_cells[i].plain !== 99)
        $fatal(1, "a member declared without a qualifier was chosen");
    end
    if (g.dyn_cells.size() !== 3 || g.q_cells.size() !== 2)
      $fatal(1, "an array of structures took sizes %0d and %0d",
             g.dyn_cells.size(), g.q_cells.size());
    foreach (g.dyn_cells[i])
      if (!cell_holds(g.dyn_cells[i], 20 + i))
        $fatal(1, "dyn_cells[%0d] missed its constraint", i);
    foreach (g.q_cells[i])
      if (!cell_holds(g.q_cells[i], 30 + i))
        $fatal(1, "q_cells[%0d] missed its constraint", i);
    if (g.keyed.num() !== 2 || !cell_holds(g.keyed[2], 42) ||
        !cell_holds(g.keyed[5], 45) || g.keyed[5].plain !== 99)
      $fatal(1, "an associative array of structures missed its constraint");
    foreach (g.nests[i]) begin
      if (!cell_holds(g.nests[i].inner, 50 + i))
        $fatal(1, "nests[%0d].inner missed its constraint", i);
      foreach (g.nests[i].row[j])
        if (g.nests[i].row[j] !== j + 1)
          $fatal(1, "nests[%0d].row[%0d] missed its constraint", i, j);
    end
    foreach (g.holders[i])
      if (g.holders[i].tag !== 60 + i || g.holders[i].d.size() !== 2 + i ||
          g.holders[i].item.v !== 42)
        $fatal(1, "holders[%0d] missed its constraint or its object", i);

    // A member of one element, one whole element, and a member of a structure
    // within an element, each switched off, keep their values.
    g.fixed_cells[1].x.rand_mode(0);
    g.dyn_cells[0].rand_mode(0);
    g.nests[0].inner.level.rand_mode(0);
    if (g.fixed_cells[1].x.rand_mode() !== 0 ||
        g.fixed_cells[0].x.rand_mode() !== 1 ||
        g.fixed_cells[1].level.rand_mode() !== 1)
      $fatal(1, "a member of an element answered the wrong mode");
    if (g.dyn_cells[0].level.rand_mode() !== 0)
      $fatal(1, "a member of an element switched off answered %0d",
             g.dyn_cells[0].level.rand_mode());
    g.dyn_cells[0].level = HIGH;
    g.nests[0].inner.level = HIGH;
    for (int call = 0; call < 4; call++) begin
      if (g.randomize() !== 1) $fatal(1, "call %0d with modes off failed", call);
      if (g.fixed_cells[1].x !== 11 || g.dyn_cells[0].level !== HIGH ||
          g.nests[0].inner.level !== HIGH)
        $fatal(1, "a part switched off was chosen");
    end

    // A call that fails changes no member.
    g.fixed_cells[0].x = 3;
    ok = g.randomize() with { fixed_cells[0].x == 1; };
    if (ok !== 0) $fatal(1, "a call whose constraints conflict answered %0d", ok);
    if (g.fixed_cells[0].x !== 3) $fatal(1, "a failed call changed a member");

    // A listed member is chosen whatever its mode (LRM 18.11).
    foreach (g.fixed_cells[i]) begin
      g.fixed_cells[i].x = 0;
      g.fixed_cells[i].plain = 7;
    end
    if (g.randomize(fixed_cells) !== 1)
      $fatal(1, "a call listing an array of structures failed");
    if (!cell_holds(g.fixed_cells[0], 10) || !cell_holds(g.fixed_cells[1], 11) ||
        g.fixed_cells[0].plain !== 7)
      $fatal(1, "a listed array of structures chose the wrong members");

    // A listed structure not declared random chooses the members its type
    // declares random, an array's size among them, and its handle member
    // brings the object it names.
    g.lone.item.v = 0;
    if (g.randomize(lone) with { lone.d.size() == 3; lone.tag == 5; } !== 1)
      $fatal(1, "a call listing a structure holding a handle failed");
    if (g.lone.d.size() !== 3 || g.lone.tag !== 5 || g.lone.item.v !== 42)
      $fatal(1, "a listed structure chose size %0d, tag %0d, object value %0d",
             g.lone.d.size(), g.lone.tag, g.lone.item.v);

    scope_cells[0].plain = 8;
    if (std::randomize(scope_cells) with { foreach (scope_cells[i]) scope_cells[i].x == 70 + i; } !== 1)
      $fatal(1, "a scope's call listing an array of structures failed");
    if (!cell_holds(scope_cells[1], 71) || scope_cells[0].plain !== 8)
      $fatal(1, "a scope's listed array of structures chose the wrong members");

    $display("All checks passed");
  end
endmodule
