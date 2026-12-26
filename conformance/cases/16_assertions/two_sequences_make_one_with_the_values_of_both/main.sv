// A sequence made of two matches once for every match of each that together make
// one, and goes on with the local variables either of the two has set (LRM
// 16.10, Annex F.5.5). Which two make one is the operator's: `and` takes any two
// and ends with the later (LRM 16.9.5), `intersect` two that end together (LRM
// 16.9.6), `within` one that lies inside the other (LRM 16.9.10), `throughout`
// every match its condition holds through (LRM 16.9.9), and `first_match` those
// ending at the first tick any does (LRM 16.9.8). A match of one can thus be
// needed long after it ended, for a later one of the other, with the values it
// had set by then.
//
// They stand here alone, inside one another, begun at several ticks by one
// attempt, and with a side that matches empty. Beside them are the repetitions
// whose iterations each have a length or a condition of their own thread: a sum
// over iterations of one or two ticks, and `[->n]` and `[=n]` on a comparison
// with a local variable (LRM 16.9.2).
//
// Each stands twice, as an antecedent, which goes on from every match, and as
// the beginning of a sequence, where one good match is enough. What an attempt
// comes to is read off the recorded ticks by listing every match. A failing
// implication fails, and a sequence matches, at a tick read off the matches.
// The tick no match is left at also depends on whether any later tick could
// meet a comparison with the values an attempt has, so of the attempts that
// come to that only the count is held.
`define SETS_X (a ##[0:1] (b, x = v) ##[1:2] c)
`define SETS_Y (d ##[0:2] (a, y = w) ##1 b)
`define WINDOW (a ##[1:4] d)
`define SUMS ((a ##[1:2] b, x += v)[*2:3])
`define COMES_AGAIN ((a, x = v) ##1 (v == x)[->2])

`define BOTH_WAYS(form, matches) \
  property implied_``form; \
    int x = 0, y = 0; \
    matches |=> (w == (x + y) % 3); \
  endproperty \
  property matched_``form; \
    int x = 0, y = 0; \
    matches ##1 (w == (x + y) % 3); \
  endproperty \
  assert property (implied_``form) Pass(0, form); else Fail(0, form); \
  assert property (matched_``form) Pass(1, form); else Fail(1, form);

module Top;
  localparam int N = 600;
  // No attempt begins past here, and every one is over by the end.
  localparam int LAST = N - 60;
  localparam int FORMS = 19;

  logic clk = 0;
  logic a = 0, b = 0, c = 0, d = 0;
  int v = 0, w = 0;

  always #5 clk = ~clk;

  int got_fail[2][FORMS][N], got_pass[2][FORMS][N];
  int want_fail[FORMS][N], want_pass[FORMS][N];
  int want_passes[FORMS], want_fails[FORMS];

  function automatic void Fail(int how, int form);
    got_fail[how][form][int'($time) / 10]++;
  endfunction
  function automatic void Pass(int how, int form);
    got_pass[how][form][int'($time) / 10]++;
  endfunction

  default clocking @(posedge clk);
  endclocking

  `BOTH_WAYS(0, first_match(`SETS_X))
  `BOTH_WAYS(1, (`SETS_X and `SETS_Y))
  `BOTH_WAYS(2, (`SETS_X intersect `SETS_Y))
  `BOTH_WAYS(3, (`SETS_X within `WINDOW))
  `BOTH_WAYS(4, ((c || d) throughout `SETS_X))
  `BOTH_WAYS(5, (b ##[0:2] (`SETS_X and `SETS_Y)))
  `BOTH_WAYS(6, first_match(`SETS_X and `SETS_Y))
  `BOTH_WAYS(7, (first_match(`SETS_X) and (b ##[0:2] `SETS_Y)))
  `BOTH_WAYS(8, ((`SETS_X intersect `SETS_Y) within `WINDOW))
  `BOTH_WAYS(9, `SUMS)
  `BOTH_WAYS(10, `COMES_AGAIN)
  `BOTH_WAYS(11, first_match(`SUMS))
  `BOTH_WAYS(12, (`COMES_AGAIN and `SETS_Y))
  `BOTH_WAYS(13, (`SETS_X[*0:1] and `SETS_Y))
  `BOTH_WAYS(14, ((a, x = v) ##1 (v == x)[=1:2] ##1 c))
  `BOTH_WAYS(15,
             ((a, x = v) ##1
              ((c || v == x) throughout (b ##[1:2] (d, y = w) ##1 b))))
  `BOTH_WAYS(16, ((a ##[1:2] b)[*2:3]))
  `BOTH_WAYS(17, (b ##[0:2] first_match(`SETS_X)))
  `BOTH_WAYS(18, (d ##1 ((a, x = v)[*0:1] and (b, y = w)[*0:1])))

  logic at_a[N], at_b[N], at_c[N], at_d[N];
  int at_v[N], at_w[N];

  typedef struct {
    int last;
    int x;
    int y;
  } match_t;
  typedef match_t matches_t[$];

  function automatic matches_t SetsX(int s);
    if (!at_a[s]) return {};
    for (int set = s; set <= s + 1; set++) begin
      if (!at_b[set]) continue;
      for (int t = set + 1; t <= set + 2; t++)
        if (at_c[t]) SetsX.push_back('{t, at_v[set], 0});
    end
  endfunction
  function automatic matches_t SetsY(int s);
    if (!at_d[s]) return {};
    for (int set = s; set <= s + 2; set++)
      if (at_a[set] && at_b[set + 1])
        SetsY.push_back('{set + 1, 0, at_w[set]});
  endfunction
  function automatic matches_t Window(int s);
    if (!at_a[s]) return {};
    for (int t = s + 1; t <= s + 4; t++)
      if (at_d[t]) Window.push_back('{t, 0, 0});
  endfunction
  // One side's variable is left at 0 by the other.
  function automatic match_t Joined(match_t l, match_t r);
    return '{l.last > r.last ? l.last : r.last, l.x + r.x, l.y + r.y};
  endfunction
  function automatic matches_t Both(matches_t l, matches_t r);
    foreach (l[i]) foreach (r[j]) Both.push_back(Joined(l[i], r[j]));
  endfunction
  function automatic matches_t Together(matches_t l, matches_t r);
    foreach (l[i]) foreach (r[j])
      if (l[i].last == r[j].last) Together.push_back(Joined(l[i], r[j]));
  endfunction
  function automatic matches_t First(matches_t all);
    int first = N;
    foreach (all[i]) if (all[i].last < first) first = all[i].last;
    foreach (all[i]) if (all[i].last == first) First.push_back(all[i]);
  endfunction
  // Every iteration a way on, `done` of them done.
  function automatic matches_t Sums(int s, int done, int x, bit adds);
    if (done == 3 || !at_a[s]) return {};
    for (int t = s + 1; t <= s + 2; t++) begin
      automatic int sum = adds ? x + at_v[t] : 0;
      automatic matches_t more;
      if (!at_b[t]) continue;
      if (done >= 1) Sums.push_back('{t, sum, 0});
      more = Sums(t + 1, done + 1, sum, adds);
      Sums = {Sums, more};
    end
  endfunction
  function automatic matches_t ComesAgain(int s);
    int seen = 0;
    if (!at_a[s]) return {};
    for (int t = s + 1; t < N; t++)
      if (at_v[t] == at_v[s] && ++seen == 2) return '{'{t, at_v[s], 0}};
  endfunction

  function automatic matches_t MatchesOf(int form, int s);
    matches_t all, inner;
    case (form)
      0: return First(SetsX(s));
      1: return Both(SetsX(s), SetsY(s));
      2: return Together(SetsX(s), SetsY(s));
      3, 8: begin
        inner = Window(s);
        foreach (inner[i]) begin
          for (int from = s; from <= inner[i].last; from++) begin
            automatic matches_t held =
                form == 3 ? SetsX(from) : Together(SetsX(from), SetsY(from));
            foreach (held[j])
              if (held[j].last <= inner[i].last)
                all.push_back(Joined(held[j], inner[i]));
          end
        end
      end
      4: begin
        inner = SetsX(s);
        foreach (inner[i]) begin
          automatic bit holds = 1;
          for (int t = s; t <= inner[i].last; t++) holds &= at_c[t] || at_d[t];
          if (holds) all.push_back(inner[i]);
        end
      end
      5: if (at_b[s])
        for (int from = s; from <= s + 2; from++)
          all = {all, Both(SetsX(from), SetsY(from))};
      6: return First(Both(SetsX(s), SetsY(s)));
      7: if (at_b[s])
        for (int from = s; from <= s + 2; from++)
          all = {all, Both(First(SetsX(s)), SetsY(from))};
      9: return Sums(s, 0, 0, 1);
      10: return ComesAgain(s);
      11: return First(Sums(s, 0, 0, 1));
      12: return Both(ComesAgain(s), SetsY(s));
      // An empty match has ended before the first tick, with nothing set.
      13: return {SetsY(s), Both(SetsX(s), SetsY(s))};
      14: if (at_a[s]) begin
        automatic int seen = 0;
        for (int t = s + 1; t < N; t++) begin
          if (at_v[t] == at_v[s]) seen++;
          if (seen == 3) break;
          if (seen >= 1 && t + 1 < N && at_c[t + 1])
            all.push_back('{t + 1, at_v[s], 0});
        end
      end
      15: if (at_a[s] && at_b[s + 1]) begin
        for (int set = s + 2; set <= s + 3; set++) begin
          automatic bit holds = 1;
          for (int t = s + 1; t <= set + 1; t++)
            holds &= at_c[t] || at_v[t] == at_v[s];
          if (holds && at_d[set] && at_b[set + 1])
            all.push_back('{set + 1, at_v[s], at_w[set]});
        end
      end
      16: return Sums(s, 0, 0, 0);
      17: if (at_b[s])
        for (int from = s; from <= s + 2; from++)
          all = {all, First(SetsX(from))};
      // Two empty matches make one, which leaves `d` to end the whole.
      18: if (at_d[s]) begin
        all.push_back('{s, 0, 0});
        if (at_a[s + 1]) all.push_back('{s + 1, at_v[s + 1], 0});
        if (at_b[s + 1]) all.push_back('{s + 1, 0, at_w[s + 1]});
        if (at_a[s + 1] && at_b[s + 1])
          all.push_back('{s + 1, at_v[s + 1], at_w[s + 1]});
      end
      default: ;
    endcase
    return all;
  endfunction

  function automatic void Attempt(int form, int s);
    matches_t all = MatchesOf(form, s);
    int fails_at = N, matches_at = N;
    foreach (all[i]) begin
      automatic int t = all[i].last + 1;
      if (at_w[t] == (all[i].x + all[i].y) % 3) begin
        if (t < matches_at) matches_at = t;
      end else begin
        if (t < fails_at) fails_at = t;
      end
    end
    if (fails_at < N) want_fail[form][fails_at]++;
    else if (all.size() != 0) want_passes[form]++;
    if (matches_at < N) want_pass[form][matches_at]++;
    else want_fails[form]++;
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
      w = Next(3);
      // Each value comes again soon enough for every count to be reached.
      if (k >= LAST) begin
        {a, b, c, d} = '0;
        v = k % 3;
      end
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
    for (int form = 0; form < FORMS; form++) begin
      automatic int failed = 0, held = 0, passes = 0, fails = 0;
      for (int s = 0; s < N - 30; s++) Attempt(form, s);
      for (int k = 0; k < N; k++) begin
        if (got_fail[0][form][k] !== want_fail[form][k])
          $fatal(1, "form %0d, tick %0d: %0d failed, expected %0d", form, k,
                 got_fail[0][form][k], want_fail[form][k]);
        if (got_pass[1][form][k] !== want_pass[form][k])
          $fatal(1, "form %0d, tick %0d: %0d matched, expected %0d", form, k,
                 got_pass[1][form][k], want_pass[form][k]);
        failed += want_fail[form][k];
        held += want_pass[form][k];
        passes += got_pass[0][form][k];
        if (k < N - 30) fails += got_fail[1][form][k];
      end
      if (passes != want_passes[form])
        $fatal(1, "form %0d: %0d held, expected %0d", form, passes,
               want_passes[form]);
      if (fails != want_fails[form])
        $fatal(1, "form %0d: %0d never matched, expected %0d", form, fails,
               want_fails[form]);
      // The scramble reaches both answers of every form.
      if (failed < 5 || held < 5 || passes < 5 || fails < 5)
        $fatal(1, "form %0d: %0d failed, %0d matched, %0d held, %0d did not",
               form, failed, held, passes, fails);
    end
    $display("All checks passed");
  end
endmodule
