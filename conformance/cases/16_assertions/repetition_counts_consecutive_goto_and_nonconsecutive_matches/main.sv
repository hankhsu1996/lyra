// A repetition counts matches of its operand (LRM 16.9.2). `b[*m:n]` is b at m
// to n consecutive ticks, its maximum may be `$`, `[*]` is `[*0:$]` and `[+]`
// is `[*1:$]`; a count of zero matches empty, and `(s ##1 b[*0] ##1 e)` is
// `(s ##1 e)` (LRM 16.9.2.1). So do two sequences a tick apart that both match
// empty, and one repeated that does (Annex F.5.2). A delay with nothing before
// it, `##[m:n] b`, is `1[*m:n] ##1 b` (Annex F.3.4.2.2), so it matches empty
// too where m is 0 and b does. `b[->m:n]` ends at the tick of the m-th to n-th
// b after its start, which need not be consecutive, and `b[=m:n]` is the same
// count of b's ending at any tick before the next b. A sequence of more than
// one tick repeats too, each match followed by the next one tick on.
//
// A cover statement counts each attempt that matches once (LRM 16.14.3). An
// attempt still in flight when the run ends holds only where its sequence is
// weak (Annex F.5.3.1), and a weak one fails only once no continuation of the
// trace could still match it, where a tick that does not count toward a goto or
// nonconsecutive repetition is one such continuation.
module Top;
  logic clk = 0;
  logic s = 0, r = 0, e = 0;
  logic g = 0, h = 0, f = 0;
  logic p = 0, q = 0;

  always #5 clk = ~clk;

  // Ticks k = 0..12 land at 10k + 5, and each value is written at 10k, so the
  // tick reads it sampled.
  localparam logic [0:12] S = 13'b1000001000100;
  localparam logic [0:12] R = 13'b0111000100000;
  localparam logic [0:12] E = 13'b0000100010010;
  localparam logic [0:12] G = 13'b1000000010000;
  localparam logic [0:12] H = 13'b0010100001100;
  localparam logic [0:12] F = 13'b0000001100011;
  localparam logic [0:12] P = 13'b1010100001000;
  localparam logic [0:12] Q = 13'b0101010000100;

  initial begin
    for (int k = 0; k < 13; k++) begin
      s = S[k];
      r = R[k];
      e = E[k];
      g = G[k];
      h = H[k];
      f = F[k];
      p = P[k];
      q = Q[k];
      #10;
    end
  end

  initial #130 $finish;

  int unbounded = 0, bounded = 0, optional = 0, none = 0, delayed = 0;
  int at_least_two = 0;
  int plus = 0, star = 0;
  int both_optional = 0, optional_twice = 0;
  int set_in_both = 0, set_twice = 0;
  int goto_two = 0, goto_range = 0, nonconsecutive = 0;
  int pair_twice = 0, pair_thrice_on = 0, pair_then_p = 0;
  int pairs_then_neither = 0;
  int ended_pass = 0, ended_fail = 0;
  int weak_goto_pass = 0, weak_goto_fail = 0;
  int strong_goto_pass = 0, strong_goto_fail = 0;
  int timed_pass = 0, timed_fail = 0;
  int many_pass = 0, many_fail = 0;
  int up_to_many_pass = 0, up_to_many_fail = 0;
  int many_ticks_pass = 0, many_ticks_fail = 0;

  // `s` holds at k = 0, 6, 10, `r` at 1, 2, 3, 7, `e` at 4, 8, 11.
  c_unbounded: cover property (@(posedge clk) s ##1 r[*1:$] ##1 e) unbounded++;
  c_bounded: cover property (@(posedge clk) s ##1 r[*1:2] ##1 e) bounded++;
  c_optional: cover property (@(posedge clk) s ##1 r[*0:1] ##1 e) optional++;
  c_none: cover property (@(posedge clk) s ##1 r[*0] ##1 e) none++;
  c_delayed: cover property (@(posedge clk) s ##1 (##[0:1] r[*0:1]) ##1 e)
    delayed++;
  c_at_least_two: cover property (@(posedge clk) s ##1 r[*2:$] ##1 e)
    at_least_two++;
  c_plus: cover property (@(posedge clk) s ##1 r[+] ##1 e) plus++;
  c_star: cover property (@(posedge clk) s ##1 r[*] ##1 e) star++;
  c_both_optional: cover property (@(posedge clk) r[*0:1] ##1 g[*0:1] ##1 e)
    both_optional++;
  c_optional_twice: cover property (@(posedge clk) (r[*0:1])[*2] ##1 e)
    optional_twice++;
  property SetInBoth;
    int v;
    @(posedge clk) (s, v = 1) ##1 (r, v = 2)[*0:1] ##1 (g, v = 3)[*0:1]
        ##1 (e && v != 0);
  endproperty
  c_set_in_both: cover property (SetInBoth) set_in_both++;
  property SetTwice;
    int v;
    @(posedge clk) (s, v = 1) ##1 ((r, v = 2)[*0:1])[*2] ##1 (e && v != 0);
  endproperty
  c_set_twice: cover property (SetTwice) set_twice++;
  a_ended: assert property (@(posedge clk) s |=> r[*1:$] ##1 e)
      ended_pass++;
    else
      ended_fail++;

  // `g` holds at k = 0, 8, `h` at 2, 4, 9, 10, `f` at 6, 7, 11, 12.
  c_goto_two: cover property (@(posedge clk) g ##1 h[->2] ##1 f) goto_two++;
  c_goto_range: cover property (@(posedge clk) g ##1 h[->1:3] ##1 f)
    goto_range++;
  c_nonconsecutive: cover property (@(posedge clk) g ##1 h[=2] ##1 f)
    nonconsecutive++;
  a_weak_goto: assert property (@(posedge clk) g |=> h[->3])
      weak_goto_pass++;
    else
      weak_goto_fail++;
  a_strong_goto: assert property (@(posedge clk) g |=> strong(h[->3]))
      strong_goto_pass++;
    else
      strong_goto_fail++;
  a_timed: assert property (@(posedge clk) g |=> (1 ##4 1) intersect h[=2])
      timed_pass++;
    else
      timed_fail++;

  // `p` holds at k = 0, 2, 4, 9, `q` at 1, 3, 5, 10.
  c_pair_twice: cover property (@(posedge clk) (p ##1 q)[*2]) pair_twice++;
  c_pair_thrice_on: cover property (@(posedge clk) (p ##1 q)[*3:$])
    pair_thrice_on++;
  c_pair_then_p: cover property (@(posedge clk) (p ##1 q)[*2:3] ##1 p)
    pair_then_p++;
  c_pairs_then_neither: cover property (
      @(posedge clk) (p ##1 q)[*1:$] ##1 (!p && !q)) pairs_then_neither++;

  // Counts no run comes near.
  localparam int Many = 2147483647;
  a_many: assert property (@(posedge clk) p |-> (p ##1 q ##1 1)[*Many])
      many_pass++;
    else
      many_fail++;
  a_up_to_many: assert property (
      @(posedge clk) p |-> (p ##1 q ##1 1)[*1:Many])
      up_to_many_pass++;
    else
      up_to_many_fail++;
  a_many_ticks: assert property (@(posedge clk) p |-> (1 ##1 1)[*Many])
      many_ticks_pass++;
    else
      many_ticks_fail++;

  function automatic void check(string name, int got, int want);
    if (got !== want)
      $fatal(1, "%s was covered %0d times, expected %0d", name, got, want);
  endfunction

  function automatic void check_answers(string name, int passes, int fails,
                                        int want_passes, int want_fails);
    if (passes !== want_passes || fails !== want_fails)
      $fatal(1, "%s held %0d and failed %0d times, expected %0d and %0d", name,
             passes, fails, want_passes, want_fails);
  endfunction

  final begin
    // From 0, `r` at 1..3 then `e` at 4; from 6, `r` at 7 then `e` at 8; from
    // 10 there is no `r` at 11.
    check("s ##1 r[*1:$] ##1 e", unbounded, 2);
    check("s ##1 r[*1:2] ##1 e", bounded, 1);
    // From 10, no `r` at all and `e` at 11.
    check("s ##1 r[*0:1] ##1 e", optional, 2);
    check("s ##1 r[*0] ##1 e", none, 1);
    // From 6, one tick of `1` then `e` at 8; from 10, the empty match then
    // `e` at 11.
    check("s ##1 (##[0:1] r[*0:1]) ##1 e", delayed, 2);
    check("s ##1 r[*2:$] ##1 e", at_least_two, 1);
    check("s ##1 r[+] ##1 e", plus, 2);
    check("s ##1 r[*] ##1 e", star, 3);
    // From 4, 8 and 11 nothing but `e`, and from 3 and 7 `r` before it. No `g`
    // is a tick before an `e`.
    check("r[*0:1] ##1 g[*0:1] ##1 e", both_optional, 5);
    // From 2 as well, with `r` at 2 and 3.
    check("(r[*0:1])[*2] ##1 e", optional_twice, 6);
    // From 6, `r` at 7 then `e` at 8; from 10, `e` at 11.
    check("s ##1 r[*0:1] ##1 g[*0:1] ##1 e", set_in_both, 2);
    check("s ##1 (r[*0:1])[*2] ##1 e", set_twice, 2);
    // The attempt at 10 fails at 11, where neither `r` nor `e` holds.
    check_answers("s |=> r[*1:$] ##1 e", ended_pass, ended_fail, 12, 1);
    // From 0 the second `h` is at 4 and no `f` at 5; from 8 it is at 10 and
    // `f` at 11.
    check("g ##1 h[->2] ##1 f", goto_two, 1);
    // From 0 the `h`s at 2, 4 and 9 are each followed by no `f`.
    check("g ##1 h[->1:3] ##1 f", goto_range, 1);
    // From 0 two `h`s are seen at any tick from 4 to 8, so `f` at 6 ends it;
    // from 8 the same holds from 10 on, and `f` at 11 ends it.
    check("g ##1 h[=2] ##1 f", nonconsecutive, 2);
    // From 8 the third `h` never comes.
    check_answers("g |=> h[->3]", weak_goto_pass, weak_goto_fail, 13, 0);
    check_answers("g |=> strong(h[->3])", strong_goto_pass, strong_goto_fail,
                  12, 1);
    // From 1 the second `h` is at 4 and the match lasts to 8, so it meets the
    // left operand's end at 5. From 9 the second `h` is at 10, and the end at
    // 13 comes after the run's.
    check_answers("g |=> (1 ##4 1) intersect h[=2]", timed_pass, timed_fail, 13,
                  0);
    check("(p ##1 q)[*2]", pair_twice, 2);
    check("(p ##1 q)[*3:$]", pair_thrice_on, 1);
    check("(p ##1 q)[*2:3] ##1 p", pair_then_p, 1);
    // From 0, 2 and 4 the last pair ends at 5, and from 9 the only one at 10.
    check("(p ##1 q)[*1:$] ##1 (!p && !q)", pairs_then_neither, 4);
    // From 0, 2, 4 and 9 the first three ticks match and no `p` is at the tick
    // after them, 3, 5, 7 and 12.
    check_answers("p |-> (p ##1 q ##1 1)[*Many]", many_pass, many_fail, 9, 4);
    check_answers("p |-> (p ##1 q ##1 1)[*1:Many]", up_to_many_pass,
                  up_to_many_fail, 13, 0);
    // The run ends long before the last of them, which is no failure.
    check_answers("p |-> (1 ##1 1)[*Many]", many_ticks_pass, many_ticks_fail,
                  13, 0);
    $display("All checks passed");
  end
endmodule
