// A local variable has a copy of its own for each attempt and, where a sequence
// matches in more than one way, for each way (LRM 16.10, Annex F.5.5), so what
// is read later is what that way set, however many ticks pass between and
// whatever another way or another attempt sets meanwhile. An implication holds
// where its consequent holds for every match of its antecedent, each with its
// own values (Annex F.5.6).
//
// The properties differ in how a value can be set and what lies between that
// and its read: a window, an `or`, an `and`, a `first_match`, a repetition whose
// every iteration sets the variable again before, at or after the read of the
// iteration before it, a value set at one of several ticks, an `intersect`, a
// goto repetition, formals that are local variables, an `until`, an abort, two
// assignments in one match, and an assignment to what two ways ending at one
// tick each have their own value of. How many iterations of a longer sequence are
// done is known of each way as well (LRM 16.9.2). One has a hundred
// attempts wait for one tick, where each calls a subroutine with its own value
// (LRM 16.11), however many of them have the same.
//
// The values follow a fixed scramble, so many attempts with different values
// are in flight together. What each comes to is read off the recorded ticks one
// attempt at a time, by listing every way its antecedent matches.
module Top;
  localparam int N = 600;
  localparam int P = 18;

  logic clk = 0;
  logic a = 0, b = 0, c = 0, d = 0, e = 0;
  int v = 0, w = 0;

  always #5 clk = ~clk;

  int got_fail[P][N], got_pass[P][N];
  int want_fail[P][N], want_pass[P][N];

  function automatic void Fail(int p);
    got_fail[p][int'($time) / 10]++;
  endfunction
  function automatic void Pass(int p);
    got_pass[p][int'($time) / 10]++;
  endfunction

  // How many calls each value was given to at each tick.
  int got_seen[3][N], want_seen[3][N];
  function automatic void Seen(int x);
    got_seen[x][int'($time) / 10]++;
  endfunction

  default clocking @(posedge clk);
  endclocking

  property p_window;
    int x;
    (a, x = v) |=> ##[0:3] (w == x);
  endproperty
  property p_either;
    int x;
    ((a, x = v) or (b, x = w)) ##1 1 |-> ##[1:3] (w == x);
  endproperty
  property p_both;
    int x, y;
    ((a, x = v) ##1 b) and ((c, y = w) ##[1:2] d) |-> (x == y);
  endproperty
  property p_first;
    int x;
    first_match(a ##[0:1] (b, x = v) ##[1:2] c) |-> (w == x);
  endproperty
  // The sum is read as the next iteration sets it.
  property p_sum;
    int x = 0;
    (a, x += v)[*1:3] ##1 b |-> (w == x);
  endproperty
  // The sum is read a tick after the next iteration has set it.
  property p_sum_later;
    int x = 0;
    (a, x += v)[*1:3] ##2 b |-> (w == x);
  endproperty
  // One tick reads the sum just set and the one before it.
  property p_sum_window;
    int x = 0;
    (a, x += v)[*1:3] ##[0:1] (w == x) |-> b;
  endproperty
  property p_either_repeated;
    int x = 0;
    ((a, x += v) or (b, x += w))[*1:3] ##1 c |-> (w == x);
  endproperty
  property p_set_at_any;
    int x;
    a ##[1:3] (b, x = v) ##[1:2] c |-> (w == x);
  endproperty
  property p_repeated;
    a |-> (b ##1 c)[*2:4] ##1 d;
  endproperty
  property p_intersect;
    int x;
    ((a, x = v) ##[1:3] b) intersect (c ##2 1) |-> (w == x);
  endproperty
  property p_goto;
    int x;
    (a, x = v) ##1 b[->2] |-> (w == x);
  endproperty
  sequence s_one_more(local output int o, local input int i);
    int k = i + 1;
    (a, o = k) ##1 b;
  endsequence
  property p_formals;
    int x;
    s_one_more(x, v) |-> ##1 (w == x);
  endproperty
  property p_until;
    int x;
    (a, x = v) |=> c until (w == x);
  endproperty
  property p_abort;
    int x;
    (a, x = v) |=> sync_reject_on (c && d) ##2 (w == x);
  endproperty
  property p_two_items;
    int x, y;
    (a, x = v, y = w) ##1 (b, x = x + y, y = x) |-> ##1 (w == x || v == y);
  endproperty
  property p_many;
    int x;
    (a, x = v) ##1 (e[->1], Seen(x)) |-> (w == x);
  endproperty
  // Where v is 1 the two ways differ in x alone, and one sets it to what the
  // other has.
  property p_set_after_either;
    int x = 0, y;
    ((((c, y = v)[*1:2], x = 1) or (a, y = 1)), x = x + 1) ##1 b
      |-> (w == x + y);
  endproperty

  assert property (p_window) Pass(0); else Fail(0);
  assert property (p_either) Pass(1); else Fail(1);
  assert property (p_both) Pass(2); else Fail(2);
  assert property (p_first) Pass(3); else Fail(3);
  assert property (p_sum) Pass(4); else Fail(4);
  assert property (p_sum_later) Pass(5); else Fail(5);
  assert property (p_sum_window) Pass(6); else Fail(6);
  assert property (p_either_repeated) Pass(7); else Fail(7);
  assert property (p_set_at_any) Pass(8); else Fail(8);
  assert property (p_repeated) Pass(9); else Fail(9);
  assert property (p_intersect) Pass(10); else Fail(10);
  assert property (p_goto) Pass(11); else Fail(11);
  assert property (p_formals) Pass(12); else Fail(12);
  assert property (p_until) Pass(13); else Fail(13);
  assert property (p_abort) Pass(14); else Fail(14);
  assert property (p_two_items) Pass(15); else Fail(15);
  assert property (p_many) Pass(16); else Fail(16);
  assert property (p_set_after_either) Pass(17); else Fail(17);

  logic at_a[N], at_b[N], at_c[N], at_d[N], at_e[N];
  int at_v[N], at_w[N];

  // Of the attempt being read: whether its antecedent matched, the first tick
  // the property fails at, and the last tick anything of it was looked at.
  bit matched;
  int fails_at;
  int over_at;

  function automatic void Looked(int t);
    if (t > over_at) over_at = t;
  endfunction

  // The antecedent matched, and what it implies is settled at `t`.
  function automatic void Implied(int t, bit holds);
    matched = 1;
    Looked(t);
    if (!holds && t < fails_at) fails_at = t;
  endfunction

  // `##[0:last] (w == x)` from `t`.
  function automatic void ImpliedWithin(int t, int last, int x);
    for (int k = t; k < t + last; k++) begin
      if (at_w[k] == x) begin
        Implied(k, 1);
        return;
      end
    end
    Implied(t + last, at_w[t + last] == x);
  endfunction

  // `##1 b |-> (w == sum)` from a match at `t`.
  function automatic void ImpliedAfter(int t, int sum);
    Looked(t + 1);
    if (at_b[t + 1]) Implied(t + 1, at_w[t + 1] == sum);
  endfunction

  // Every way on of the repetitions of a sum, `done` iterations done, the next
  // one looked at at `t`.
  function automatic void Sum(int p, int t, int done, int x);
    if (done == 3) return;
    Looked(t);
    for (int way = 0; way < 2; way++) begin
      automatic int sum = x + (way == 0 ? at_v[t] : at_w[t]);
      if (way == 0 ? !at_a[t] : !(at_b[t] && p == 7)) continue;
      case (p)
        4: begin
          Looked(t + 1);
          if (at_b[t + 1]) Implied(t + 1, at_w[t + 1] == sum);
        end
        5: begin
          Looked(t + 2);
          if (at_b[t + 2]) Implied(t + 2, at_w[t + 2] == sum);
        end
        6: begin
          Looked(t + 1);
          for (int k = t; k <= t + 1; k++)
            if (at_w[k] == sum) Implied(k, at_b[k]);
        end
        7: begin
          Looked(t + 1);
          if (at_c[t + 1]) Implied(t + 1, at_w[t + 1] == sum);
        end
        default: ;
      endcase
      Sum(p, t + 1, done + 1, sum);
    end
  endfunction

  function automatic void Attempt(int p, int s);
    automatic int x = at_v[s], y = at_w[s];
    automatic int t, seen;
    matched = 0;
    fails_at = N;
    over_at = s;
    case (p)
      0: if (at_a[s]) ImpliedWithin(s + 1, 3, x);
      1: begin
        if (at_a[s]) ImpliedWithin(s + 2, 2, x);
        if (at_b[s]) ImpliedWithin(s + 2, 2, y);
      end
      2: if (at_a[s] && at_c[s]) begin
        Looked(s + 1);
        if (at_b[s + 1]) begin
          Looked(s + 2);
          for (t = s + 1; t <= s + 2; t++) if (at_d[t]) Implied(t, x == y);
        end
      end
      3: if (at_a[s]) begin
        Looked(s + 1);
        for (t = s + 1; t <= s + 3 && !matched; t++) begin
          for (int set = s; set <= s + 1; set++) begin
            if (!at_b[set] || t < set + 1 || t > set + 2) continue;
            Looked(t);
            if (at_c[t]) Implied(t, at_w[t] == at_v[set]);
          end
        end
      end
      4, 5, 6, 7: Sum(p, s, 0, 0);
      8: if (at_a[s]) begin
        Looked(s + 3);
        for (int set = s + 1; set <= s + 3; set++) if (at_b[set]) begin
          Looked(set + 2);
          for (t = set + 1; t <= set + 2; t++)
            if (at_c[t]) Implied(t, at_w[t] == at_v[set]);
        end
      end
      9: if (at_a[s]) begin
        t = s;
        for (int done = 0; ; done++) begin
          if (done >= 2 && at_d[t]) begin Implied(t, 1); break; end
          if (done == 4 || !at_b[t]) begin Implied(t, 0); break; end
          if (!at_c[t + 1]) begin Implied(t + 1, 0); break; end
          t += 2;
        end
      end
      10: if (at_a[s] && at_c[s]) begin
        Looked(s + 2);
        if (at_b[s + 2]) Implied(s + 2, at_w[s + 2] == x);
      end
      11: if (at_a[s]) begin
        seen = 0;
        for (t = s + 1; t < N && seen < 2; t++) if (at_b[t]) seen++;
        if (seen == 2) Implied(t - 1, at_w[t - 1] == x);
      end
      12: if (at_a[s]) begin
        Looked(s + 1);
        if (at_b[s + 1]) Implied(s + 2, at_w[s + 2] == x + 1);
      end
      13: if (at_a[s]) begin
        t = s + 1;
        while (at_w[t] != x && at_c[t]) t++;
        Implied(t, at_w[t] == x);
      end
      14: if (at_a[s]) begin
        t = s + 1;
        while (t < s + 3 && !(at_c[t] && at_d[t])) t++;
        Implied(t, !(at_c[t] && at_d[t]) && at_w[t] == x);
      end
      15: if (at_a[s]) begin
        Looked(s + 1);
        if (at_b[s + 1])
          Implied(s + 2, at_w[s + 2] == x + y || at_v[s + 2] == x + y);
      end
      16: if (at_a[s]) begin
        t = s + 1;
        while (!at_e[t]) t++;
        want_seen[x][t]++;
        Implied(t, at_w[t] == x);
      end
      17: begin
        if (at_a[s]) ImpliedAfter(s, 2);
        if (at_c[s]) begin
          ImpliedAfter(s, 2 + x);
          if (at_c[s + 1]) ImpliedAfter(s + 1, 2 + at_v[s + 1]);
        end
      end
      default: ;
    endcase
    if (fails_at < N) want_fail[p][fails_at]++;
    else if (matched) want_pass[p][over_at]++;
  endfunction

  logic [31:0] r = 32'h2545F491;
  function automatic int Next(int below);
    r ^= r << 13;
    r ^= r >> 17;
    r ^= r << 5;
    return int'(r[30:0]) % below;
  endfunction

  initial begin
    // An attempt whose antecedent never matches is counted nowhere.
    $assertvacuousoff(0);
    for (int k = 0; k < N; k++) begin
      a = Next(3) != 0;
      b = Next(3) != 0;
      c = Next(3) != 0;
      d = Next(2) != 0;
      v = Next(3);
      w = Next(5);
      // Nothing begins near the end, so every attempt is over before it.
      if (k >= N - 12) {a, b, c, d} = '0;
      e = k % 150 == 149;
      at_e[k] = e;
      at_a[k] = a;
      at_b[k] = b;
      at_c[k] = c;
      at_d[k] = d;
      at_v[k] = v;
      at_w[k] = w;
      #10;
    end
    $finish;
  end

  final begin
    for (int p = 0; p < P; p++) begin
      automatic int failed = 0, held = 0;
      for (int s = 0; s < N - 8; s++) Attempt(p, s);
      for (int k = 0; k < N; k++) begin
        if (got_fail[p][k] !== want_fail[p][k])
          $fatal(1, "property %0d, tick %0d: %0d failed, expected %0d", p, k,
                 got_fail[p][k], want_fail[p][k]);
        if (got_pass[p][k] !== want_pass[p][k])
          $fatal(1, "property %0d, tick %0d: %0d held, expected %0d", p, k,
                 got_pass[p][k], want_pass[p][k]);
        failed += want_fail[p][k];
        held += want_pass[p][k];
      end
      // The scramble reaches both answers of every property.
      if (failed < 5 || held < 5)
        $fatal(1, "property %0d: only %0d failed and %0d held", p, failed,
               held);
    end
    foreach (got_seen[x, k]) begin
      if (got_seen[x][k] !== want_seen[x][k])
        $fatal(1, "value %0d, tick %0d: %0d calls, expected %0d", x, k,
               got_seen[x][k], want_seen[x][k]);
    end
    $display("All checks passed");
  end
endmodule
