// Sequences compose from the same start (LRM 16.9). `s1 and s2` matches once
// both have matched, at the later end point, whichever operand that is and
// however deep the `and` nests, and an operand admitting an empty match has
// matched from the start; written where a property stands, an `and` of two
// sequences is still this operator (LRM A.2.10). `s1 intersect s2` matches only
// where they end at the same tick, and `s1 or s2` at every match of either (LRM
// 16.9.2.1, 16.9.5, 16.9.6, 16.9.7). `b throughout s` is a match of s at every tick of which b
// holds (LRM 16.9.9), and `s1 within s2` a match of s2 that a match of s1 lies
// inside, start and end (LRM 16.9.10). `first_match(s)` keeps only the matches
// of the first tick s matches at (LRM 16.9.8), so an implication triggered by it
// evaluates its consequent once where the bare sequence would evaluate it at
// every match. An operand begun at several ticks of one attempt is matched from
// each apart, so both sides of an `and` and the matches a `first_match` chooses
// among are those of one beginning.
//
// A cover statement counts each attempt that matches once, however many
// matches it has (LRM 16.14.3).
module Top;
  logic clk = 0;
  logic a = 0, b = 0, c = 0, d = 0, e = 0, g = 0;

  always #5 clk = ~clk;

  // Ticks k = 0..9 land at 10k + 5, and each value is written at 10k, so the
  // tick reads it sampled.
  localparam logic [0:9] A = 10'b1000100000;
  localparam logic [0:9] B = 10'b0100010000;
  localparam logic [0:9] C = 10'b1000100100;
  localparam logic [0:9] D = 10'b0010000000;
  localparam logic [0:9] E = 10'b0100000000;
  localparam logic [0:9] G = 10'b1110111100;

  initial begin
    for (int k = 0; k < 10; k++) begin
      a = A[k];
      b = B[k];
      c = C[k];
      d = D[k];
      e = E[k];
      g = G[k];
      #10;
    end
  end

  initial #100 $finish;

  int and_one_late = 0, and_both = 0, and_then = 0;
  int nested_pass = 0, nested_fail = 0;
  int and_empty = 0, and_empty_right = 0, and_both_empty = 0;
  int and_property_pass = 0, and_property_fail = 0;
  int and_clocked_pass = 0, and_clocked_fail = 0;
  int intersect_apart = 0, intersect_together = 0;
  int either = 0, either_twice = 0;
  int plain = 0, held_throughout = 0;
  int within_b = 0, within_d = 0;
  int first_pass = 0, first_fail = 0, every_pass = 0, every_fail = 0;
  int and_of_two_starts = 0, and_of_one_start = 0;
  int first_of_each_start = 0, first_and_no_other = 0, first_of_counts = 0;
  int first_of_first = 0, first_of_each_pass = 0, first_of_each_fail = 0;

  // `a` holds at k = 0, 4, `b` at 1, 5, `c` at 0, 4, 7, `d` at 2.
  c_and_one_late: cover property (@(posedge clk) (a ##1 b) and (c ##[1:3] d))
    and_one_late++;
  c_and_both: cover property (@(posedge clk) (a ##[1:3] b) and (c ##2 1))
    and_both++;
  c_and_then:
    cover property (@(posedge clk) ((a ##1 b) and (c ##2 1)) ##1 g) and_then++;
  a_nested:
    assert property (@(posedge clk)
        (((a ##1 b) and (c ##2 1)) and (1 ##3 1)) |-> g)
      nested_pass++;
    else
      nested_fail++;
  c_and_empty:
    cover property (@(posedge clk) (a[*0:1] and (d ##1 1)) ##0 1) and_empty++;
  c_and_empty_right:
    cover property (@(posedge clk) (a and b[*0:1]) ##1 e) and_empty_right++;
  c_and_both_empty:
    cover property (@(posedge clk) (a[*0:1] and b[*0:1]) ##1 d)
      and_both_empty++;
  a_and_property: assert property (@(posedge clk) a[*0:1] and (d ##1 1))
      and_property_pass++;
    else
      and_property_fail++;
  a_and_clocked:
    assert property (@(posedge clk) (@(posedge clk) a[*0:1]) and (d ##1 1))
      and_clocked_pass++;
    else
      and_clocked_fail++;
  c_intersect_apart:
    cover property (@(posedge clk) (a ##[1:3] b) intersect (c ##2 1))
      intersect_apart++;
  c_intersect_together:
    cover property (@(posedge clk) (a ##[1:3] b) intersect (c ##1 1))
      intersect_together++;
  c_either: cover property (@(posedge clk) (a ##1 b) or (d ##1 1)) either++;
  c_either_twice:
    cover property (@(posedge clk) (a ##1 b) or (c ##[1:3] d)) either_twice++;

  // `g` holds at every tick but k = 3, 8, 9.
  c_plain: cover property (@(posedge clk) a ##[3:4] c) plain++;
  c_throughout: cover property (@(posedge clk) g throughout (a ##[3:4] c))
    held_throughout++;
  c_within_b: cover property (@(posedge clk) (b ##1 1) within (a ##[3:5] c))
    within_b++;
  c_within_d: cover property (@(posedge clk) (d ##1 1) within (a ##[3:5] c))
    within_d++;

  // `e` holds at k = 1 only.
  a_first: assert property (@(posedge clk) first_match(a ##[0:4] c) |=> e)
      first_pass++;
    else
      first_fail++;
  a_every: assert property (@(posedge clk) (a ##[0:4] c) |=> e)
      every_pass++;
    else
      every_fail++;

  c_and_of_two_starts:
    cover property (@(posedge clk) a ##[0:2] ((c ##1 1) and (b ##1 1)))
      and_of_two_starts++;
  c_and_of_one_start:
    cover property (@(posedge clk) a ##[0:2] ((1 ##2 1) and (b ##1 1)) ##1 g)
      and_of_one_start++;
  c_first_of_each_start:
    cover property (@(posedge clk)
        a ##[2:3] first_match(1 ##[2:4] c) ##1 !g)
      first_of_each_start++;
  c_first_and_no_other:
    cover property (@(posedge clk)
        a ##[0:1] first_match(1 ##[0:7] c) ##1 !g)
      first_and_no_other++;
  c_first_of_counts:
    cover property (@(posedge clk) a ##[0:1] first_match(g[->3:4]) ##1 !g)
      first_of_counts++;
  c_first_of_first:
    cover property (@(posedge clk)
        (a ##0 first_match(1 ##[0:1] first_match(1 ##[4:6] c)) ##1 !g)
        or (1 ##9 0))
      first_of_first++;
  a_first_of_each:
    assert property (@(posedge clk)
        a |-> 1 ##[0:1] first_match(1 ##[1:2] c))
      first_of_each_pass++;
    else
      first_of_each_fail++;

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
    // From 4, `b` at 5 matches the left operand and no `d` follows `c`.
    check("(a ##1 b) and (c ##[1:3] d)", and_one_late, 1);
    // From 0 the operands end at 1 and 2, from 4 at 5 and 6.
    check("(a ##[1:3] b) and (c ##2 1)", and_both, 2);
    // From 0 the `and` ends at 2, and `g` does not hold at 3; from 4 it ends
    // at 6, and `g` holds at 7.
    check("((a ##1 b) and (c ##2 1)) ##1 g", and_then, 1);
    // The inner `and` ends at 2 and 6, the outer at 3 and 7, where `g` fails
    // and holds; every other attempt holds vacuously.
    check_answers("(((a ##1 b) and (c ##2 1)) and (1 ##3 1)) |-> g",
                  nested_pass, nested_fail, 9, 1);
    // From 2 `a` does not hold, and its empty match pairs with the right
    // operand's at 3.
    check("(a[*0:1] and (d ##1 1)) ##0 1", and_empty, 1);
    // From 0 `b` does not hold, so only the empty match of `b[*0:1]` pairs
    // with `a`, and `e` holds at 1.
    check("(a and b[*0:1]) ##1 e", and_empty_right, 1);
    // From 1 the empty match of `a[*0:1]` pairs with `b` at 1, and `d` holds
    // at 2; from 2 both operands match empty, and `d` holds there (LRM
    // 16.9.2.1).
    check("(a[*0:1] and b[*0:1]) ##1 d", and_both_empty, 2);
    // From 2 the empty match of `a[*0:1]` pairs with `d ##1 1`, which every
    // other attempt fails at its start.
    check_answers("a[*0:1] and (d ##1 1)", and_property_pass, and_property_fail,
                  1, 9);
    // A clocking event on an operand keeps it a sequence (LRM A.2.10), so the
    // `and` is still the sequence operator and answers the same.
    check_answers("(@(posedge clk) a[*0:1]) and (d ##1 1)", and_clocked_pass,
                  and_clocked_fail, 1, 9);
    check("(a ##[1:3] b) intersect (c ##2 1)", intersect_apart, 0);
    check("(a ##[1:3] b) intersect (c ##1 1)", intersect_together, 2);
    // From 0 and 4 the left operand matches, from 2 the right one.
    check("(a ##1 b) or (d ##1 1)", either, 3);
    // From 0 both operands match, at 1 and at 2, which is one attempt.
    check("(a ##1 b) or (c ##[1:3] d)", either_twice, 2);
    // From 0 `c` at 4 ends it, from 4 `c` at 7.
    check("a ##[3:4] c", plain, 2);
    // From 0 `g` does not hold at 3.
    check("g throughout (a ##[3:4] c)", held_throughout, 1);
    // From 0 the outer sequence spans 0 to 4 and from 4 it spans 4 to 7; `b`
    // starts a match inside each, and `d` only inside the first.
    check("(b ##1 1) within (a ##[3:5] c)", within_b, 2);
    check("(d ##1 1) within (a ##[3:5] c)", within_d, 1);
    // From 0 the antecedent matches at 0 and at 4; only the first is kept,
    // and `e` holds at 1. From 4 it matches at 4 and `e` does not hold at 5.
    check_answers("first_match(a ##[0:4] c) |=> e", first_pass, first_fail, 9,
                  1);
    check_answers("(a ##[0:4] c) |=> e", every_pass, every_fail, 8, 2);
    // From 0 `c` holds at 0 and `b` at 1, from 4 `c` at 4 and `b` at 5, so no
    // tick begins both operands.
    check("a ##[0:2] ((c ##1 1) and (b ##1 1))", and_of_two_starts, 0);
    // The `and` begins with `b`, at 1 and at 5, and ends two ticks on, at 3 and
    // at 7; `g` holds at 4 and not at 8.
    check("a ##[0:2] ((1 ##2 1) and (b ##1 1)) ##1 g", and_of_one_start, 1);
    // From 0 the first match begun at 2 ends at 4 and the one begun at 3 ends
    // at 7, and `g` does not hold at 8.
    check("a ##[2:3] first_match(1 ##[2:4] c) ##1 !g", first_of_each_start, 1);
    // From 0 the first matches end at 0 and at 4, and `g` holds at 1 and at 5;
    // from 4 they end at 4 and at 7.
    check("a ##[0:1] first_match(1 ##[0:7] c) ##1 !g", first_and_no_other, 1);
    // From 0 `g` holds a third time at 2 where counted from 0, and from 4 at 7
    // where counted from 5.
    check("a ##[0:1] first_match(g[->3:4]) ##1 !g", first_of_counts, 2);
    // From 0 the inner first match begun at 0 ends at 4, and `g` holds at 5; the
    // one begun at 1 ends at 7, which is not the first of the outer one. From 4
    // `c` holds at neither 8 nor 9. The other operand never matches, and keeps
    // the attempt from 0 going past 7.
    check("(a ##0 first_match(1 ##[0:1] first_match(1 ##[4:6] c)) ##1 !g) or ..",
          first_of_first, 0);
    // From 0 `c` holds at none of 1 to 3; from 4 it holds at 7, two after 5.
    check_answers("a |-> 1 ##[0:1] first_match(1 ##[1:2] c)",
                  first_of_each_pass, first_of_each_fail, 9, 1);
    $display("All checks passed");
  end
endmodule
