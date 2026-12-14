// LRM 18.4 has the call resize an array by its size constraint and then
// randomize its elements, and its example draws the size over its range before
// the elements. Lyra reads that as an order: the size is drawn first, each
// size as likely as another where some assignment of the elements and the rest
// completes it, however many do, and the elements after. Here the sizes 1 to
// 4 all have an answer, and `a` can be 1 only at size 1 where `d[0]` is 1, so
// `a` is 1 in one call of eight. A uniform draw over every legal assignment
// would make it one in sixteen, and one over `a` and the size together one in
// five. Over 4000 calls the count falls within 400 and 600 in all but a
// negligible share of runs. The same holds where only a `foreach` reads the
// elements: under `d.size() <= x` every size 0 to 3 has an answer, so 0 is
// drawn in one call of four, 1000 of 4000 falling within 880 and 1120 in all
// but a negligible share of runs. An array of arrays holds the sizes of its
// rows as it holds their elements, so its own size is drawn before them: under
// `r.size() inside {[1:2]}` with each row's size free over 0 to 3, 2 is drawn
// in half the calls, 2000 of 4000 falling within 1860 and 2140 in all but a
// negligible share of runs.
module Top;
  class Unordered;
    rand bit a;
    rand bit d[];
    constraint c { d.size() inside {[1:4]}; d[0] == a; a -> d.size() == 1; }
  endclass

  class Iterated;
    rand bit [1:0] x;
    rand bit d[];
    constraint c { d.size() <= x; foreach (d[i]) d[i] == 0; }
  endclass

  class Rows;
    rand bit [1:0] r[][];
    constraint c {
      r.size() inside {[1:2]};
      r[0].size() inside {[0:3]};
      r[1].size() inside {[0:3]};
    }
  endclass

  initial begin
    static Unordered unordered = new;
    static Iterated iterated = new;
    static Rows rows = new;
    int ones;
    int empty;
    int twos;
    for (int n = 0; n < 4000; n++) begin
      if (unordered.randomize() !== 1) $fatal(1, "the call failed");
      ones += unordered.a;
      if (iterated.randomize() !== 1) $fatal(1, "the iterated call failed");
      if (iterated.d.size() == 0) empty++;
      rows.r = new[2];
      if (rows.randomize() !== 1) $fatal(1, "the rows' call failed");
      if (rows.r.size() == 2) twos++;
    end
    if (ones < 400 || ones > 600) $fatal(1, "a was 1 in %0d of 4000 calls", ones);
    if (empty < 880 || empty > 1120) $fatal(1, "the size was 0 in %0d of 4000 calls", empty);
    if (twos < 1860 || twos > 2140) $fatal(1, "the rows were 2 in %0d of 4000 calls", twos);
    $display("All checks passed");
  end
endmodule
