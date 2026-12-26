// An attempt begins at every tick (LRM 16.14.5), and each answers for itself:
// what its own ticks say (Annex F), as the controls stood when it began (LRM
// 20.11), and not at all where its disable condition held at any time from its
// start to its end (LRM 16.12) or a kill came between. That is so whatever the
// attempts beside it wait for: a tick, a window of ticks, a window with no end,
// a run of a value, a window after a tick, or one of two sequences.
//
// The values, the disable condition and the controls follow a fixed scramble,
// so many attempts are in flight together and several settle in one step. What
// each attempt comes to is read off the recorded ticks one attempt at a time,
// each property by its own loop, and the statements that ran in each step are
// counted against it. An attempt still in flight as the run ends holds, or
// fails where its sequence is strong (Annex F.5.3.1), and one whose `a |=> b`
// has seen only `a` never matched its antecedent, so it holds vacuously.
module Top;
  localparam int N = 600;
  localparam int P = 8;

  logic clk = 0;
  logic a = 0, b = 0, c = 0;
  logic rst = 0;

  int got_fail[P][N + 1], got_pass[P][N + 1];
  int want_fail[P][N + 1], want_pass[P][N + 1];

  function automatic void Fail(int p);
    got_fail[p][int'($time) / 10]++;
  endfunction
  function automatic void Pass(int p);
    got_pass[p][int'($time) / 10]++;
  endfunction

  default disable iff (rst);
  assert property (@(posedge clk) a |=> b) Pass(0); else Fail(0);
  assert property (@(posedge clk) a |-> ##[1:3] b ##1 c) Pass(1); else Fail(1);
  assert property (@(posedge clk) a |-> strong(##[1:$] b ##1 c)) Pass(2);
  else Fail(2);
  assert property (@(posedge clk) a |-> ##2 b ##[1:$] c) Pass(3); else Fail(3);
  assert property (@(posedge clk) a |-> b [*4] ##1 c) Pass(4); else Fail(4);
  assert property (@(posedge clk) (a ##1 b) or (b ##1 c)) Pass(5);
  else Fail(5);
  assert property (@(posedge clk) a |-> b until c) Pass(6); else Fail(6);
  cover property (@(posedge clk) a ##1 b ##[0:2] c) Pass(7);

  // What was seen at each tick, and of the disable condition and a kill between
  // it and the next.
  logic at_a[N], at_b[N], at_c[N];
  logic disabled_at[N], disabled_after[N], killed_after[N];
  logic checks[N], fails_run[N], passes_run[N], vacuous_run[N];

  typedef enum {FAILS, HOLDS, HOLDS_VACUOUSLY, COVERS_NOTHING} answer_t;

  // What the attempt beginning at tick `s` comes to, and the tick it does.
  function automatic answer_t Answer(int p, int s, output int at);
    at = s;
    case (p)
      0: begin
        if (!at_a[s]) return HOLDS_VACUOUSLY;
        at = s + 1;
        if (at == N) return HOLDS_VACUOUSLY;
        return at_b[at] ? HOLDS : FAILS;
      end
      1: begin
        if (!at_a[s]) return HOLDS_VACUOUSLY;
        for (at = s + 1; at < N; at++) begin
          if (at >= s + 2 && at_b[at - 1] && at_c[at]) return HOLDS;
          if (at >= s + 3 && !at_b[at]) return FAILS;
          if (at == s + 4) return FAILS;
        end
        return HOLDS;
      end
      2: begin
        if (!at_a[s]) return HOLDS_VACUOUSLY;
        for (at = s + 2; at < N; at++)
          if (at_b[at - 1] && at_c[at]) return HOLDS;
        at = N;
        return FAILS;
      end
      3: begin
        if (!at_a[s]) return HOLDS_VACUOUSLY;
        at = s + 2;
        if (at < N && !at_b[at]) return FAILS;
        for (at = s + 3; at < N; at++) if (at_c[at]) return HOLDS;
        at = N;
        return HOLDS;
      end
      4: begin
        if (!at_a[s]) return HOLDS_VACUOUSLY;
        for (at = s; at < s + 4 && at < N; at++) if (!at_b[at]) return FAILS;
        return at == N || at_c[at] ? HOLDS : FAILS;
      end
      5: begin
        if (!at_a[s] && !at_b[s]) return FAILS;
        at = s + 1;
        if (at == N) return HOLDS;
        return (at_a[s] && at_b[at]) || (at_b[s] && at_c[at]) ? HOLDS : FAILS;
      end
      6: begin
        if (!at_a[s]) return HOLDS_VACUOUSLY;
        for (at = s; at < N; at++) begin
          if (at_c[at]) return HOLDS;
          if (!at_b[at]) return FAILS;
        end
        return HOLDS;
      end
      7: begin
        if (!at_a[s] || s + 1 == N || !at_b[s + 1]) return COVERS_NOTHING;
        for (at = s + 1; at <= s + 3 && at < N; at++) if (at_c[at]) return HOLDS;
        return COVERS_NOTHING;
      end
    endcase
  endfunction

  function automatic void Expect(int p, int s);
    int at;
    answer_t answer = Answer(p, s, at);
    if (!checks[s]) return;
    if (disabled_at[s]) return;
    for (int k = s; k < at; k++) begin
      if (disabled_after[k] || killed_after[k]) return;
      if (k + 1 < N && disabled_at[k + 1]) return;
    end
    case (answer)
      FAILS: want_fail[p][at] += fails_run[s];
      HOLDS: want_pass[p][at] += passes_run[s];
      HOLDS_VACUOUSLY: want_pass[p][at] += vacuous_run[s];
      default: ;
    endcase
  endfunction

  always #5 clk = ~clk;

  logic [31:0] r = 32'h2545F491;
  function automatic int Next(int below);
    r ^= r << 13;
    r ^= r >> 17;
    r ^= r << 5;
    return int'(r[30:0]) % below;
  endfunction

  initial begin
    automatic logic on = 1, fail_on = 1, pass_on = 1, vacuous_on = 1;
    for (int k = 0; k < N; k++) begin
      // `b` is rare for a while, so attempts gather, and then common.
      a = Next(3) != 0;
      b = (k % 100 < 30) ? Next(12) == 0 : Next(4) != 0;
      // Nothing waiting for `b` near the end meets it.
      if (k >= N - 10) b = 0;
      c = Next(2) != 0;
      #1;
      at_a[k] = a;
      at_b[k] = b;
      at_c[k] = c;
      disabled_at[k] = rst;
      checks[k] = on;
      fails_run[k] = fail_on;
      passes_run[k] = pass_on;
      vacuous_run[k] = vacuous_on;
      disabled_after[k] = 0;
      killed_after[k] = 0;
      #6;
      if (k >= N - 20) begin
        // Whatever begins near the end is checked and runs its statement.
        rst = 0;
        $asserton;
        $assertfailon;
        $assertpasson;
        {on, fail_on, pass_on, vacuous_on} = '1;
      end else case (Next(40))
        0: begin
          disabled_after[k] = 1;
          rst = 1;
          #1 rst = 0;
        end
        1: begin
          disabled_after[k] = 1;
          rst = 1;
        end
        2: begin killed_after[k] = 1; $assertkill; on = 0; end
        3: begin $assertoff; on = 0; end
        4: begin $assertfailoff; fail_on = 0; end
        5: begin $assertpassoff; pass_on = 0; vacuous_on = 0; end
        6: begin $assertvacuousoff; vacuous_on = 0; end
        7, 8, 9: begin $assertfailon; fail_on = 1; end
        10, 11, 12: begin $assertpasson; pass_on = 1; vacuous_on = 1; end
        13: begin $assertnonvacuouson; pass_on = 1; end
        default: if (rst || !on) begin
          rst = 0;
          $asserton;
          on = 1;
        end
      endcase
      // Where the disable condition was held over from a tick, it was high for
      // a while after it.
      if (disabled_at[k]) disabled_after[k] = 1;
      #(10 * (k + 1) - $time);
    end
    $finish;
  end

  final begin
    automatic int failed = 0, held = 0, together = 0;
    for (int p = 0; p < P; p++) begin
      for (int s = 0; s < N; s++) Expect(p, s);
      for (int k = 0; k <= N; k++) begin
        if (got_fail[p][k] !== want_fail[p][k])
          $fatal(1, "property %0d, tick %0d: %0d failed, expected %0d", p, k,
                 got_fail[p][k], want_fail[p][k]);
        if (got_pass[p][k] !== want_pass[p][k])
          $fatal(1, "property %0d, tick %0d: %0d held, expected %0d", p, k,
                 got_pass[p][k], want_pass[p][k]);
        failed += want_fail[p][k];
        held += want_pass[p][k];
        if (want_fail[p][k] > 1 || want_pass[p][k] > 1) together++;
      end
    end
    // The scramble reaches what the case is about.
    if (failed < 100 || held < 100 || together < 100)
      $fatal(1, "only %0d failed, %0d held and %0d settled together", failed,
             held, together);
    if (want_fail[2][N] < 2 || want_pass[1][N] < 2)
      $fatal(1, "as the run ends %0d fail and %0d hold", want_fail[2][N],
             want_pass[1][N]);
    $display("All checks passed");
  end
endmodule
