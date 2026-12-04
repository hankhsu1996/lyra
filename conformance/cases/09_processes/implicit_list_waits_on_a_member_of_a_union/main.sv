// An implicit list holds the longest static prefix of each read (LRM 9.2.2.2.1,
// 9.4.2.2, 11.5.3), and a member select is one: s.u.a of a union inside a
// structure, and t.A of a tagged union, are each their own. The list's events
// are changes in the value of what it holds (LRM 9.4.2), so a write of another
// member of the structure, a write of the same value to the member, and a whole
// assignment giving the member the same value run nothing, while one giving it
// another value runs the procedure once. An `always_comb` runs once at time
// zero (LRM 9.2.2.2.2), and an `always @*` once more for the one change of `go`
// it also reads.
module Top;
  typedef union {
    int a;
    int b;
  } u_t;
  typedef struct {
    int x;
    u_t u;
  } s_t;
  typedef union tagged {
    int A;
    int B;
  } t_t;

  s_t s;
  t_t t = tagged A 0;
  int go = 0;

  int u_comb, t_comb, u_star, t_star;
  int u_runs, t_runs, u_star_runs, t_star_runs;

  always_comb begin
    u_runs = u_runs + 1;
    u_comb = s.u.a;
  end
  always_comb begin
    t_runs = t_runs + 1;
    t_comb = t.A;
  end

  always @* begin
    if (go) u_star_runs = u_star_runs + 1;
    u_star = s.u.a;
  end
  always @* begin
    if (go) t_star_runs = t_star_runs + 1;
    t_star = t.A;
  end

  initial begin
    #1;
    go = 1;
    #1;
    // Writes that leave each member as it was.
    s.x = 5;
    s.u.a = 0;
    t = tagged A 0;
    #1;
    // Writes that give each member another value.
    s.u.a = 3;
    t = tagged A 4;
    #1;
  end

  final begin
    if (u_comb !== 3) $fatal(1, "u_comb was %0d, expected 3", u_comb);
    if (t_comb !== 4) $fatal(1, "t_comb was %0d, expected 4", t_comb);
    if (u_runs !== 2)
      $fatal(1, "an always_comb reading s.u.a ran %0d times, expected 2",
             u_runs);
    if (t_runs !== 2)
      $fatal(1, "an always_comb reading t.A ran %0d times, expected 2", t_runs);
    if (u_star_runs !== 2)
      $fatal(1, "an always @* reading s.u.a ran %0d times, expected 2",
             u_star_runs);
    if (t_star_runs !== 2)
      $fatal(1, "an always @* reading t.A ran %0d times, expected 2",
             t_star_runs);
    $display("All checks passed");
  end
endmodule
