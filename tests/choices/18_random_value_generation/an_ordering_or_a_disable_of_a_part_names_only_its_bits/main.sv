// An ordering and a `disable soft` name random variables (LRM 18.5.9,
// 18.5.13.2), and their grammar allows a select, but no clause says whether
// a part of an integral random variable is one. The front end Lyra pins
// accepts a select of one, a bit or a part at a fixed or an indexed position,
// on either side of `before`, and Lyra takes it to name those bits alone: the
// rest of the variable is chosen with the last set, as bits no ordering names
// are, and a disable discards only what names one of those bits. Under
// `v[0] -> d == 0` and `v[1] -> d == 0`, `solve v[0] before d` sets v[0] half
// the time and v[1] with v[0] clear almost never, where ordering the whole of
// v would set v[1] alone a quarter of the time.
module Top;
  class Parts;
    typedef struct { rand bit [3:0] m; int other; } pair_t;
    rand bit [1:0] v;
    rand bit [7:0] d;
    rand bit [15:0] data;
    rand bit [3:0] elements[2];
    rand pair_t pair;
    rand int n;
    int at = 1;

    constraint ruled { v[0] -> d == 0; v[1] -> d == 0; n inside {[0:9]}; }
    constraint by_bit { solve v[0] before d; }
    constraint by_part { solve data[3:0] before n; }
    constraint by_indexed_part { solve data[at +: 2] before n; }
    constraint after_part { solve n before data[7:4]; }
    constraint by_element_bit { solve elements[1][0] before d; }
    constraint by_member_bit { solve pair.m[2] before d; }
  endclass

  class Halves;
    rand bit [7:0] data;
    constraint low { soft data[3:0] == 6; }
    constraint high { soft data[7:4] == 9; }
    constraint dropped { disable soft data[5]; }
  endclass

  int calls;
  int violations;
  int low_set;
  int high_alone;
  int low_kept;
  int high_kept;

  initial begin
    Parts p;
    Halves h;
    p = new;
    h = new;
    calls = -1;
    violations = -1;
    low_set = -1;
    high_alone = -1;
    low_kept = -1;
    high_kept = -1;

    calls = 0;
    violations = 0;
    low_set = 0;
    high_alone = 0;
    low_kept = 0;
    high_kept = 0;
    for (int k = 0; k < 400; k++) begin
      calls += p.randomize();
      if (p.v[0] && p.d != 0) violations++;
      if (p.v[1] && p.d != 0) violations++;
      if (!(p.n inside {[0:9]})) violations++;
      low_set += p.v[0];
      if (p.v == 2) high_alone++;
      calls += h.randomize();
      if (h.data[3:0] == 6) low_kept++;
      if (h.data[7:4] == 9) high_kept++;
    end

    if (calls !== 800) $fatal(1, "%0d of 800 calls succeeded", calls);
    if (violations !== 0) $fatal(1, "%0d constraint violations", violations);
    // Chosen first on its own, v[0] is 1 about half the time.
    if (low_set < 150 || low_set > 250)
      $fatal(1, "v[0] was set %0d times in 400", low_set);
    // With v[0] clear, v[1] set leaves d one value of 256.
    if (high_alone > 20)
      $fatal(1, "v was 2 %0d times in 400", high_alone);
    // data[5] lies in the upper soft constraint's bits alone, so only that
    // one is discarded and the upper half is uniform over 16 values.
    if (low_kept !== 400)
      $fatal(1, "data[3:0] was 6 %0d times in 400", low_kept);
    if (high_kept > 75)
      $fatal(1, "data[7:4] was 9 %0d times in 400", high_kept);
    $display("All checks passed");
  end
endmodule
