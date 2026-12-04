// An implicit list holds the longest static prefix of each read (LRM 9.2.2.2.1,
// 9.4.2.2), and an indexing select is a static prefix where its prefix is one
// and its index is a constant expression (LRM 11.5.3), whatever kind of array
// it selects from: q[2] of a queue, d[2] of a dynamic array, a[2] of an
// associative array and s[2] of a string are each their own. The list's events
// are changes in the value of what it holds (LRM 9.4.2), so a write that leaves
// that element's value as it was runs nothing: a write of another element, an
// element added or removed elsewhere, a resize that keeps it, a whole
// assignment that gives it the same value, a write of the same value to it.
// One that moves another value into it -- a push at the front, a reverse,
// removing the entry, a shorter string -- runs the procedure once. An
// `always_comb` runs once at time zero (LRM 9.2.2.2.2), and an `always @*` once
// more for the one change of `go` it also reads.
module Top;
  int q[$] = '{0, 1, 2, 3};
  int d[] = '{0, 1, 2, 3};
  int a[int] = '{0: 0, 1: 1, 2: 2, 3: 3};
  string s = "abcd";

  int q_comb, d_comb, a_comb, s_comb;
  int q_star, d_star, a_star, s_star;
  int q_runs, d_runs, a_runs, s_runs;
  int q_star_runs, d_star_runs, a_star_runs, s_star_runs;
  int go = 0;

  always_comb begin
    q_runs = q_runs + 1;
    q_comb = q[2];
  end
  always_comb begin
    d_runs = d_runs + 1;
    d_comb = d[2];
  end
  always_comb begin
    a_runs = a_runs + 1;
    a_comb = a[2];
  end
  always_comb begin
    s_runs = s_runs + 1;
    s_comb = s[2];
  end

  always @* begin
    if (go) q_star_runs = q_star_runs + 1;
    q_star = q[2];
  end
  always @* begin
    if (go) d_star_runs = d_star_runs + 1;
    d_star = d[2];
  end
  always @* begin
    if (go) a_star_runs = a_star_runs + 1;
    a_star = a[2];
  end
  always @* begin
    if (go) s_star_runs = s_star_runs + 1;
    s_star = s[2];
  end

  initial begin
    #1;
    go = 1;
    #1;
    // Writes that leave each element as it was.
    q[0] = 9;
    d[0] = 9;
    a[0] = 9;
    s[0] = "z";
    #1;
    q.push_back(4);
    a[7] = 7;
    s = {s, "e"};
    #1;
    q = '{8, 1, 2, 3, 4};
    d = '{8, 1, 2, 3};
    a.delete(3);
    s = "yzcde";
    #1;
    q.delete(4);
    d = new[6](d);
    a[2] = 2;
    s[2] = "c";
    #1;
    q[2] = 2;
    d[2] = 2;
    #1;
    // Writes that move another value into each element.
    q.push_front(7);
    d.reverse();
    a.delete(2);
    s = "xyz";
    #1;
  end

  final begin
    if (q_comb !== 1) $fatal(1, "q_comb was %0d, expected 1", q_comb);
    if (d_comb !== 3) $fatal(1, "d_comb was %0d, expected 3", d_comb);
    if (a_comb !== 0) $fatal(1, "a_comb was %0d, expected 0", a_comb);
    if (s_comb !== "z") $fatal(1, "s_comb was %0d, expected %0d", s_comb, "z");
    if (q_runs !== 2)
      $fatal(1, "an always_comb reading q[2] ran %0d times, expected 2", q_runs);
    if (d_runs !== 2)
      $fatal(1, "an always_comb reading d[2] ran %0d times, expected 2", d_runs);
    if (a_runs !== 2)
      $fatal(1, "an always_comb reading a[2] ran %0d times, expected 2", a_runs);
    if (s_runs !== 2)
      $fatal(1, "an always_comb reading s[2] ran %0d times, expected 2", s_runs);
    if (q_star_runs !== 2)
      $fatal(1, "an always @* reading q[2] ran %0d times, expected 2", q_star_runs);
    if (d_star_runs !== 2)
      $fatal(1, "an always @* reading d[2] ran %0d times, expected 2", d_star_runs);
    if (a_star_runs !== 2)
      $fatal(1, "an always @* reading a[2] ran %0d times, expected 2", a_star_runs);
    if (s_star_runs !== 2)
      $fatal(1, "an always @* reading s[2] ran %0d times, expected 2", s_star_runs);
    $display("All checks passed");
  end
endmodule
