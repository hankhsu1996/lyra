// An associative array declared random has every element random, and its size
// and its index values are not chosen (LRM 18.4): a call chooses the element
// of each entry the array holds, whatever its index type, and a constraint
// iterating the array reads each one (LRM 18.5.8.1). A cyclic array runs each
// entry through its own cycle (LRM 18.4.2). rand_mode() names one entry by its
// index, and an entry switched off keeps its value, as does every entry of an
// array switched off as a whole, unless one is switched on again by itself
// (LRM 18.8). A call that fails leaves every entry as it was (LRM 18.6.1), and
// a scope's call lists an associative array as any other variable (LRM 18.12).
module Top;
  typedef enum bit [1:0] {RED, GREEN, BLUE} color_t;

  class Key;
  endclass

  class Table;
    rand bit [7:0] by_int[int];
    rand bit [7:0] by_color[color_t];
    rand bit [7:0] by_name[string];
    rand bit [7:0] by_wide[bit [99:0]];
    rand bit [7:0] by_key[Key];
    rand bit [7:0] by_any[*];
    rand bit [7:0] free[int];
    randc bit [1:0] cyclic[int];
    constraint int_follows { foreach (by_int[i]) by_int[i] == i + 1; }
    constraint color_follows { foreach (by_color[c]) by_color[c] == 10 + c; }
    constraint name_small { foreach (by_name[s]) by_name[s] < 50; }
    constraint wide_follows { foreach (by_wide[w]) by_wide[w] == w[7:0]; }
    constraint key_range { foreach (by_key[k]) by_key[k] inside {[200:210]}; }
  endclass

  bit [7:0] listed[string];

  initial begin
    Table t;
    Key first_key;
    Key second_key;
    bit [3:0] seen_low;
    bit [3:0] seen_high;
    int free_kept;
    int free_moved;
    int ok;

    t = new;
    first_key = new;
    second_key = new;
    t.by_int[0] = 255;
    t.by_int[3] = 255;
    t.by_int[100] = 255;
    t.by_color[GREEN] = 255;
    t.by_color[BLUE] = 255;
    t.by_name["ab"] = 255;
    t.by_name["xyz"] = 255;
    t.by_wide[100'h1_0000_0000_0000_0000_0000_0007] = 255;
    t.by_wide[100'h9] = 255;
    t.by_key[first_key] = 255;
    t.by_key[second_key] = 255;
    t.by_any[5] = 255;
    t.by_any[9] = 255;
    t.free[1] = 77;
    t.free[2] = 77;
    t.free[3] = 77;
    t.cyclic[4] = 0;
    t.cyclic[8] = 0;

    t.free[2].rand_mode(0);
    if (t.free[2].rand_mode() !== 0)
      $fatal(1, "an entry switched off answered %0d", t.free[2].rand_mode());
    if (t.free[1].rand_mode() !== 1)
      $fatal(1, "another entry was switched off too");

    free_kept = 0;
    free_moved = 0;
    seen_low = 0;
    seen_high = 0;
    for (int call = 0; call < 4; call++) begin
      if (t.randomize() !== 1) $fatal(1, "call %0d failed", call);
      if (t.free[2] == 77) free_kept++;
      if (t.free[1] != 77 || t.free[3] != 77) free_moved++;
      seen_low[t.cyclic[4]] = 1;
      seen_high[t.cyclic[8]] = 1;
    end
    if (free_kept !== 4)
      $fatal(1, "an entry switched off was kept %0d of 4 times", free_kept);
    if (free_moved === 0) $fatal(1, "the entries switched on were never chosen");
    if (seen_low !== 4'b1111 || seen_high !== 4'b1111)
      $fatal(1, "a cyclic entry repeated a value: %b %b", seen_low, seen_high);

    if (t.by_int.num() !== 3 || !t.by_int.exists(0) || !t.by_int.exists(100))
      $fatal(1, "the call changed the indices of an integer-indexed array");
    if (t.by_int[0] !== 1 || t.by_int[3] !== 4 || t.by_int[100] !== 101)
      $fatal(1, "an integer-indexed entry missed its constraint: %0d %0d %0d",
             t.by_int[0], t.by_int[3], t.by_int[100]);
    if (t.by_color.num() !== 2 || t.by_color[GREEN] !== 11 ||
        t.by_color[BLUE] !== 12)
      $fatal(1, "an enumeration-indexed entry missed its constraint");
    if (t.by_name.num() !== 2 || t.by_name["ab"] >= 50 || t.by_name["xyz"] >= 50)
      $fatal(1, "a string-indexed entry missed its constraint");
    if (t.by_wide.num() !== 2 ||
        t.by_wide[100'h1_0000_0000_0000_0000_0000_0007] !== 7 ||
        t.by_wide[100'h9] !== 9)
      $fatal(1, "a wide-indexed entry missed its constraint");
    if (t.by_key.num() !== 2 || !(t.by_key[first_key] inside {[200:210]}) ||
        !(t.by_key[second_key] inside {[200:210]}))
      $fatal(1, "a handle-indexed entry missed its constraint");
    if (t.by_any.num() !== 2 || (t.by_any[5] == 255 && t.by_any[9] == 255))
      $fatal(1, "a wildcard-indexed array was not chosen");

    // Every entry of an array switched off as a whole is held, and one entry
    // switched on again by itself is chosen.
    t.free.rand_mode(0);
    if (t.free[3].rand_mode() !== 0)
      $fatal(1, "an entry of an array switched off answered %0d",
             t.free[3].rand_mode());
    t.free[1] = 77;
    t.free[3] = 77;
    t.free[1].rand_mode(1);
    free_kept = 0;
    free_moved = 0;
    for (int call = 0; call < 4; call++) begin
      void'(t.randomize());
      if (t.free[3] == 77 && t.free[2] == 77) free_kept++;
      if (t.free[1] != 77) free_moved++;
    end
    if (free_kept !== 4)
      $fatal(1, "entries of an array switched off were kept %0d of 4 times",
             free_kept);
    if (free_moved === 0) $fatal(1, "an entry switched on again was never chosen");

    // A call that fails changes no entry.
    t.by_name["ab"] = 7;
    ok = t.randomize() with { by_name["ab"] > 100; };
    if (ok !== 0) $fatal(1, "a call whose constraints conflict answered %0d", ok);
    if (t.by_name["ab"] !== 7) $fatal(1, "a failed call changed an entry");

    listed["one"] = 200;
    listed["two"] = 200;
    if (std::randomize(listed) with { foreach (listed[s]) listed[s] < 20; } !== 1)
      $fatal(1, "a scope's call listing an associative array failed");
    if (listed.num() !== 2 || listed["one"] >= 20 || listed["two"] >= 20)
      $fatal(1, "a listed associative array was not chosen");

    $display("All checks passed");
  end
endmodule
