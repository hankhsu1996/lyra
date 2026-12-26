// An operator inside another is over once the one around it is: a `throughout`
// whose Boolean fails, an `intersect` whose sides can no longer end together,
// an abort whose condition holds (LRM 16.9.5, 16.9.6, 16.9.9, 16.12.14). What
// stands beside it goes on, and so do the attempts begun at other ticks. Of two
// aborts whose conditions hold at one tick, the outer decides.
//
// Each property here has operators three deep with others beside them, and is
// checked at every tick of a drawn trace. What each attempt comes to, and at
// which tick, is worked out alone from the recorded ticks. An attempt succeeds
// at the first tick its property holds and fails at the first it cannot (LRM
// 16.14.3).
module Top;
  localparam int N = 400;
  localparam int P = 6;
  localparam int Tail = 12;

  logic clk = 0;
  logic a = 0, b = 0, c = 0, d = 0, e = 0, x = 0, y = 0;
  always #5 clk = ~clk;

  int passed[P][N], failed[P][N];
  int want_passed[P][N], want_failed[P][N];
  function automatic void Pass(int p);
    passed[p][int'($time) / 10]++;
  endfunction
  function automatic void Fail(int p);
    failed[p][int'($time) / 10]++;
  endfunction

  default clocking @(posedge clk);
  endclocking

  assert property (
      a |-> (b throughout (c throughout (1 ##[1:4] d)))
            or (c throughout (1 ##[2:5] e)))
    Pass(0); else Fail(0);
  assert property (
      a |-> (((1 ##[1:4] b) intersect (1 ##[1:5] (c or d)))
             and (1 ##[1:3] d)) or (b ##[1:2] (c and e)))
    Pass(1); else Fail(1);
  assert property (
      sync_accept_on (x)
          (sync_reject_on (y) (a |-> 1 ##[1:5] b)) and (1 ##[0:4] c))
    Pass(2); else Fail(2);
  assert property (
      sync_reject_on (x) sync_accept_on (y) sync_reject_on (e) (1 ##[1:5] b))
    Pass(3); else Fail(3);
  assert property (
      a |-> 1 ##[0:2] ((b ##[1:3] c)
                       and (1 ##[1:2] (e throughout (1 ##[1:2] d)))))
    Pass(4); else Fail(4);
  // One in a procedure begins once the procedure has come to it, which can be
  // after its clock ticked in the time step (LRM 16.14.6).
  always @(posedge clk)
    assert property (
        sync_reject_on (x) (b until (s_eventually (a ##1 c))))
      Pass(5); else Fail(5);

  logic at_a[N], at_b[N], at_c[N], at_d[N], at_e[N], at_x[N], at_y[N];

  // A sequence begun at some tick: the first tick it matches at, or where that
  // is negative the first tick it can no longer match at.
  typedef struct {
    int first;
    int over;
  } Ends;

  function automatic void Want(int p, Ends ends);
    if (ends.first >= 0) want_passed[p][ends.first]++;
    else want_failed[p][ends.over]++;
  endfunction
  function automatic Ends Matched(int t);
    return '{first: t, over: -1};
  endfunction
  function automatic Ends Over(int t);
    return '{first: -1, over: t};
  endfunction
  function automatic int Later(int m, int n);
    return m > n ? m : n;
  endfunction
  function automatic int Sooner(int m, int n);
    return m < n ? m : n;
  endfunction
  function automatic Ends Or(Ends m, Ends n);
    if (m.first >= 0 && n.first >= 0) return Matched(Sooner(m.first, n.first));
    if (m.first >= 0) return m;
    if (n.first >= 0) return n;
    return Over(Later(m.over, n.over));
  endfunction
  function automatic Ends And(Ends m, Ends n);
    if (m.first >= 0 && n.first >= 0) return Matched(Later(m.first, n.first));
    if (m.first >= 0) return n;
    if (n.first >= 0) return m;
    return Over(Sooner(m.over, n.over));
  endfunction

  function automatic Ends BothThroughout(int s);
    for (int t = s; t <= s + 4; t++) begin
      if (!at_b[t] || !at_c[t]) return Over(t);
      if (t > s && at_d[t]) return Matched(t);
    end
    return Over(s + 4);
  endfunction
  function automatic Ends OneThroughout(int s);
    for (int t = s; t <= s + 5; t++) begin
      if (!at_c[t]) return Over(t);
      if (t > s + 1 && at_e[t]) return Matched(t);
    end
    return Over(s + 5);
  endfunction
  function automatic Ends Together(int s);
    for (int t = s + 1; t <= s + 4; t++)
      if (at_b[t] && (at_c[t] || at_d[t])) return Matched(t);
    return Over(s + 4);
  endfunction
  function automatic Ends Within(int s, int lo, int hi, logic at[N]);
    for (int t = s + lo; t <= s + hi; t++) if (at[t]) return Matched(t);
    return Over(s + hi);
  endfunction
  function automatic Ends AfterB(int s);
    if (!at_b[s]) return Over(s);
    for (int t = s + 1; t <= s + 2; t++)
      if (at_c[t] && at_e[t]) return Matched(t);
    return Over(s + 2);
  endfunction

  function automatic Ends Accepted(int s);
    automatic bit lhs = 0, rhs = 0;
    for (int t = s; t <= s + 5; t++) begin
      if (at_x[t]) return Matched(t);
      if (!lhs) begin
        if (at_y[t]) return Over(t);
        lhs = (t == s) ? !at_a[t] : at_b[t];
        if (!lhs && t == s + 5) return Over(t);
      end
      if (!rhs) begin
        rhs = at_c[t];
        if (!rhs && t == s + 4) return Over(t);
      end
      if (lhs && rhs) return Matched(t);
    end
    $fatal(1, "no answer from %0d", s);
  endfunction
  function automatic Ends Nested(int s);
    for (int t = s; t <= s + 5; t++) begin
      if (at_x[t]) return Over(t);
      if (at_y[t]) return Matched(t);
      if (at_e[t]) return Over(t);
      if (t > s && at_b[t]) return Matched(t);
    end
    return Over(s + 5);
  endfunction

  function automatic Ends EThroughout(int s);
    for (int t = s; t <= s + 2; t++) begin
      if (!at_e[t]) return Over(t);
      if (t > s && at_d[t]) return Matched(t);
    end
    return Over(s + 2);
  endfunction
  function automatic Ends BeganAt(int s);
    automatic Ends lhs = at_b[s] ? Within(s, 1, 3, at_c) : Over(s);
    return And(lhs, Or(EThroughout(s + 1), EThroughout(s + 2)));
  endfunction

  // The right side holds at the first tick already where any match is to come,
  // so what `b` is never counts.
  function automatic Ends UntilSome(int s);
    for (int t = s; t < N; t++) begin
      if (at_x[t]) return Over(t);
      if (t > s && at_a[t - 1] && at_c[t]) return Matched(t);
    end
    $fatal(1, "no answer from %0d", s);
  endfunction

  function automatic void Attempt(int s);
    Want(5, UntilSome(s));
    Want(2, Accepted(s));
    Want(3, Nested(s));
    if (!at_a[s]) begin
      Want(0, Matched(s));
      Want(1, Matched(s));
      Want(4, Matched(s));
      return;
    end
    Want(0, Or(BothThroughout(s), OneThroughout(s)));
    Want(1, Or(And(Together(s), Within(s, 1, 3, at_d)), AfterB(s)));
    Want(4, Or(BeganAt(s), Or(BeganAt(s + 1), BeganAt(s + 2))));
  endfunction

  logic [31:0] r = 32'h1D872B41;
  function automatic int Next(int below);
    r ^= r << 13;
    r ^= r >> 17;
    r ^= r << 5;
    return int'(r[30:0]) % below;
  endfunction

  initial begin
    automatic int failures = 0, successes = 0;
    for (int k = 0; k < N; k++) begin
      a = Next(5) != 0;
      b = Next(4) != 0;
      c = Next(4) != 0;
      d = Next(3) == 0;
      e = Next(3) == 0;
      x = Next(9) == 0;
      y = Next(7) == 0;
      at_a[k] = a;
      at_b[k] = b;
      at_c[k] = c;
      at_d[k] = d;
      at_e[k] = e;
      at_x[k] = x;
      at_y[k] = y;
      @(negedge clk);
    end
    for (int s = 0; s < N - Tail; s++) Attempt(s);
    for (int p = 0; p < P; p++) begin
      for (int t = 0; t < N - Tail; t++) begin
        if (passed[p][t] != want_passed[p][t])
          $fatal(1, "property %0d at %0d: %0d successes, expected %0d", p, t,
                 passed[p][t], want_passed[p][t]);
        if (failed[p][t] != want_failed[p][t])
          $fatal(1, "property %0d at %0d: %0d failures, expected %0d", p, t,
                 failed[p][t], want_failed[p][t]);
        successes += want_passed[p][t];
        failures += want_failed[p][t];
      end
    end
    if (successes < 100 || failures < 100)
      $fatal(1, "%0d successes and %0d failures drawn", successes, failures);
    $display("All checks passed");
    $finish;
  end
endmodule
