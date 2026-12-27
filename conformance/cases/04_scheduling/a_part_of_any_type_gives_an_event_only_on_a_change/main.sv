// A write of part of a variable is an update event where it changes the part
// and none where the part holds the value already (LRM 4.3), whatever the type
// of the part: bits narrow or wide, a real, a string, a class handle, a
// structure, a row of an array, a queue with a bound. An event control on a
// part is met by a change of that part alone (LRM 9.4.2), so one inside the
// part written is met only where the write changes what it reads, and one
// beside it never is. An x written over an x changes nothing.
//
// What the write goes through does not matter: a nonblocking assignment (LRM
// 10.4.2), a formal passed by reference to the part or to the variable holding
// it (LRM 13.5.2), or a value from a function that gives the array new storage
// as it is called (LRM 7.5.1). A bound drops the elements past it (LRM
// 7.10.5), so a longer queue may leave the elements read as they were. A write
// a force holds off changes nothing, and the variable keeps the forced value
// once released until it is next written (LRM 10.6.2).
module Top;
  typedef struct {
    int x;
    logic [7:0] y;
  } pair_t;

  class Item;
    int v;
  endclass

  logic [7:0] narrow [4];
  logic [199:0] wide [4];
  real reals [4];
  string texts [4];
  Item handles [4];
  pair_t pairs [4];
  pair_t alone;
  int grid [3][3];
  int dyn [];
  int que [$];
  int bounded [2][$:1];
  logic [7:0] forced;

  int n_narrow, n_wide, n_real, n_text, n_handle, n_pair, n_alone;
  int n_grid, n_dyn, n_que, n_bounded, n_forced;

  always @(narrow[2]) n_narrow++;
  always @(wide[2]) n_wide++;
  always @(reals[2]) n_real++;
  always @(texts[2]) n_text++;
  always @(handles[2]) n_handle++;
  always @(pairs[2].x) n_pair++;
  always @(alone.y) n_alone++;
  always @(grid[1][2]) n_grid++;
  always @(dyn[1]) n_dyn++;
  always @(que[1]) n_que++;
  always @(bounded[1][0]) n_bounded++;
  always @(forced) n_forced++;

  task automatic through_part(ref logic [7:0] part, input logic [7:0] value);
    part = value;
  endtask

  task automatic through_whole(ref logic [7:0] all [4], input int at,
                               input logic [7:0] value);
    all[at] = value;
  endtask

  function automatic int grow(int value);
    dyn = new[dyn.size() + 1000](dyn);
    return value;
  endfunction

  // Each write runs in a time slot of its own, so the event controls it meets
  // have been counted before the next one is made.
  task automatic expect_events(input string what, input int got,
                               input int want);
    if (got !== want)
      $fatal(1, "%s: %0d events so far, expected %0d", what, got, want);
  endtask

  initial begin
    Item item;
    pair_t pair;
    int at;
    int base;
    #1;
    item = new;
    at = 2;
    foreach (narrow[k]) narrow[k] = 0;
    foreach (wide[k]) wide[k] = 0;
    foreach (pairs[k]) pairs[k] = '{0, 0};
    alone = '{0, 0};
    dyn = new[3];
    que = '{1, 2, 3};
    bounded[1] = '{5};
    forced = 0;
    #1;

    base = n_narrow;
    narrow[at] = 0;
    #1 expect_events("narrow, its own value", n_narrow - base, 0);
    narrow[at] = 9;
    #1 expect_events("narrow, another value", n_narrow - base, 1);
    narrow[1] = 9;
    #1 expect_events("narrow, the element beside", n_narrow - base, 1);
    narrow[at] <= 9;
    #1 expect_events("narrow, nonblocking, its own value", n_narrow - base, 1);
    narrow[at] <= 77;
    #1 expect_events("narrow, nonblocking, another", n_narrow - base, 2);
    through_part(narrow[at], 77);
    #1 expect_events("narrow, by reference, its own", n_narrow - base, 2);
    through_part(narrow[at], 78);
    #1 expect_events("narrow, by reference, another", n_narrow - base, 3);
    through_whole(narrow, at, 78);
    #1 expect_events("narrow, in a referenced array, its own",
                     n_narrow - base, 3);
    through_whole(narrow, at, 79);
    #1 expect_events("narrow, in a referenced array, another",
                     n_narrow - base, 4);
    narrow[at] = 'x;
    #1 expect_events("narrow, x over a value", n_narrow - base, 5);
    narrow[at] = 'x;
    #1 expect_events("narrow, x over x", n_narrow - base, 5);
    if (narrow[1] !== 9 || narrow[at] !== 'x)
      $fatal(1, "narrow was %p", narrow);

    base = n_wide;
    wide[at] = 0;
    #1 expect_events("wide, its own value", n_wide - base, 0);
    wide[at] = 200'h1 << 190;
    #1 expect_events("wide, its top word changed", n_wide - base, 1);
    if (wide[at] !== 200'h1 << 190) $fatal(1, "wide was %h", wide[at]);

    base = n_real;
    reals[at] = 0.0;
    #1 expect_events("real, its own value", n_real - base, 0);
    reals[at] = 1.5;
    #1 expect_events("real, another value", n_real - base, 1);

    base = n_text;
    texts[at] = "";
    #1 expect_events("string, its own value", n_text - base, 0);
    texts[at] = "a string too long to lie in place";
    #1 expect_events("string, another value", n_text - base, 1);
    texts[at] = {"a string too long ", "to lie in place"};
    #1 expect_events("string, the same characters", n_text - base, 1);

    base = n_handle;
    handles[at] = null;
    #1 expect_events("handle, null over null", n_handle - base, 0);
    handles[at] = item;
    #1 expect_events("handle, an object", n_handle - base, 1);
    handles[at] = item;
    #1 expect_events("handle, the same object", n_handle - base, 1);

    base = n_pair;
    pair = '{0, 3};
    pairs[at] = pair;
    #1 expect_events("structure, the member beside", n_pair - base, 0);
    pair = '{4, 3};
    pairs[at] = pair;
    #1 expect_events("structure, the member read", n_pair - base, 1);
    pairs[at].y = 8;
    #1 expect_events("member of an element, beside", n_pair - base, 1);
    pairs[at].x = 8;
    #1 expect_events("member of an element, read", n_pair - base, 2);

    base = n_alone;
    alone.y = 0;
    #1 expect_events("member, its own value", n_alone - base, 0);
    alone.y = 1;
    #1 expect_events("member, another value", n_alone - base, 1);

    base = n_grid;
    grid[1] = '{0, 0, 0};
    #1 expect_events("row, its own value", n_grid - base, 0);
    grid[1] = '{1, 1, 0};
    #1 expect_events("row, the elements beside", n_grid - base, 0);
    grid[1] = '{1, 1, 1};
    #1 expect_events("row, the element read", n_grid - base, 1);

    base = n_dyn;
    dyn[1] = 0;
    #1 expect_events("dynamic array, its own value", n_dyn - base, 0);
    dyn[1] = 4;
    #1 expect_events("dynamic array, another value", n_dyn - base, 1);
    dyn[1] = grow(4);
    #1 if (dyn.size() !== 1003 || dyn[1] !== 4)
      $fatal(1, "dyn held %0d elements and %0d", dyn.size(), dyn[1]);
    base = n_dyn;
    dyn[1] = grow(6);
    #1 if (dyn.size() !== 2003 || dyn[1] !== 6 || n_dyn == base)
      $fatal(1, "dyn held %0d elements and %0d", dyn.size(), dyn[1]);

    base = n_que;
    que[1] = 2;
    #1 expect_events("queue, its own value", n_que - base, 0);
    que[1] = 6;
    #1 expect_events("queue, another value", n_que - base, 1);

    base = n_bounded;
    bounded[1] = '{5, 6, 7};
    #1 expect_events("bounded queue, the element read kept",
                     n_bounded - base, 0);
    if (bounded[1].size() !== 2)
      $fatal(1, "bounded held %0d elements", bounded[1].size());
    bounded[1] = '{4};
    #1 expect_events("bounded queue, the element read changed",
                     n_bounded - base, 1);

    base = n_forced;
    force forced = 8'h11;
    #1 expect_events("forced", n_forced - base, 1);
    forced[at] = 1;
    #1 expect_events("written under the force", n_forced - base, 1);
    if (forced !== 8'h11) $fatal(1, "forced was %h", forced);
    release forced;
    #1 if (forced !== 8'h11) $fatal(1, "released it was %h", forced);
    forced[at] = 0;
    #1 expect_events("released, its own value", n_forced - base, 1);
    forced[at] = 1;
    #1 expect_events("released, another value", n_forced - base, 2);
    if (forced !== 8'h15) $fatal(1, "written it was %h", forced);

    $display("All checks passed");
  end
endmodule
