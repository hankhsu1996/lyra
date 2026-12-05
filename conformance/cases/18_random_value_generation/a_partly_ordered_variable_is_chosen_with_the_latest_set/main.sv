// Variables that are partially ordered are solved with the latest set of
// ordered variables that keeps every ordering, deferred as late as possible
// (LRM 18.5.9). With c before d before e, and a before b, a is chosen with d,
// not with c: where c is 1, d is 0 and a is then 1 half the time; where c is
// 0, a and d are drawn together and a is 1 in one pair of 257. So a is 1
// about a quarter of the time, where choosing it with c would set it half the
// time.
module Top;
  class Chain;
    rand bit a;
    rand bit b;
    rand bit c;
    rand bit [7:0] d;
    rand bit e;

    constraint ruled { a -> d == 0; c -> d == 0; b == a; e == d[0]; }
    constraint ordered {
      solve c before d;
      solve d before e;
      solve a before b;
    }
  endclass

  int calls;
  int violations;
  int a_set;

  initial begin
    Chain c;
    c = new;
    calls = -1;
    violations = -1;
    a_set = -1;

    calls = 0;
    violations = 0;
    a_set = 0;
    for (int k = 0; k < 400; k++) begin
      calls += c.randomize();
      if (c.a && c.d != 0) violations++;
      if (c.c && c.d != 0) violations++;
      if (c.b != c.a || c.e != c.d[0]) violations++;
      a_set += c.a;
    end

    if (calls !== 400) $fatal(1, "%0d of 400 calls succeeded", calls);
    if (violations !== 0) $fatal(1, "%0d constraint violations", violations);
    if (a_set < 60 || a_set > 145)
      $fatal(1, "a was set %0d times in 400", a_set);
    $display("All checks passed");
  end
endmodule
