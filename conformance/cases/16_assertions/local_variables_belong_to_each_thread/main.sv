// A sequence or property may declare local variables (LRM 16.10). Each attempt
// has a copy of its own, set where the instance declaring them starts: a formal
// that is a local variable from its actual, then each declaration assignment.
// A match item assigns one where the sequence it is attached to matches, and a
// subroutine call attached to a match runs at that match, in the order the
// items are written, its arguments read there (LRM 16.11). So attempts that
// overlap in time each carry their own value to the consequent.
//
// A thread that splits keeps one copy for each way on: each operand of `or`
// carries its own (LRM 16.10 b). Where `and` or `intersect` joins two threads,
// a variable flows out of the operand assigning it (LRM 16.10 d), and an
// operand of `and` matching empty passes on what the thread brought, so two
// threads that differ go on as two (LRM 16.9.2.1). An `inout`
// formal hands the value the instance ends with back to the variable bound to
// it (LRM 16.8.2), and an instance of a sequence is a sequence wherever it
// stands, a whole consequent included (LRM 16.12.2). A sequence that begins
// with its own clocking event clocks the statement it is the whole of (LRM
// 16.13.3).
//
// A recursive instance of a property is a new instance, so a formal that is a
// local variable starts there from the actual written for it, read in the
// instance it is written in (LRM 16.12.17).
module Top;
  logic clk = 0;
  logic valid = 0, ack = 0;
  int d = 0, out = 0;

  always #5 clk = ~clk;

  // Ticks k = 0..11 land at 10k + 5, and each value is written at 10k, so the
  // tick reads it sampled. `d` is k + 1 at tick k, and `out` is the `d` of
  // three ticks before plus one, but for a wrong value at tick 7.
  localparam logic [0:11] V = 12'b111010000000;
  localparam logic [0:11] ACK = 12'b000100100000;

  initial begin
    for (int k = 0; k < 12; k++) begin
      valid = V[k];
      ack = ACK[k];
      d = k + 1;
      out = k < 3 || k == 7 ? 0 : k - 1;
      #10;
    end
  end

  initial #120 $finish;

  int noted[$];
  int either_sum = 0, either_count = 0;
  int kept_sum = 0, kept_count = 0;
  int joined[$];
  int intersected[$];
  int handed_back[$];
  int counted[$];
  int first_count = 0;

  function automatic void note(int value);
    noted.push_back(value);
  endfunction
  function automatic void add_either(int value);
    either_sum += value;
    either_count++;
  endfunction
  function automatic void add_kept(int value);
    kept_sum += value;
    kept_count++;
  endfunction
  function automatic void add_joined(int value);
    joined.push_back(value);
  endfunction
  function automatic void add_intersected(int value);
    intersected.push_back(value);
  endfunction
  function automatic void add_handed_back(int value);
    handed_back.push_back(value);
  endfunction
  function automatic void add_counted(int value);
    counted.push_back(value);
  endfunction
  function automatic void add_first();
    first_count++;
  endfunction
  int clocked[$];
  function automatic void add_clocked(int value);
    clocked.push_back(value);
  endfunction

  property p_assigned_at_start;
    int x = d;
    @(posedge clk) valid |-> ##3 (out == x + 1);
  endproperty

  property p_assigned_at_match;
    int x;
    (valid, x = d) |-> ##3 (out == x + 1);
  endproperty

  property p_formal(local input int v);
    ##3 (out == v + 1);
  endproperty

  // `ack` holds within `n` ticks.
  property p_within(local input int n);
    ack or (n > 0 and nexttime p_within(n - 1));
  endproperty

  // Two instances checked together, each counting for itself.
  property p_counts;
    int n = 0;
    (1 ##1 (1, n = n + 1)[*2] ##0 n == 2) until_with ack;
  endproperty
  property p_adds;
    int start = d, sum = d;
    (1 ##1 (1, sum = sum + 10)[*2] ##0 sum == start + 20) until_with ack;
  endproperty

  sequence s_noted;
    int x;
    (valid, x = d, note(x), x = x * 2, note(x));
  endsequence

  sequence s_either;
    int x;
    (valid, x = d) ##1 ((1, x = x + 10) or (1, x = x + 20)) ##0
        (1, add_either(x));
  endsequence

  // `out` never holds -1, so the left operand of `and` only matches empty.
  sequence s_kept;
    int x;
    (valid, x = d) ##1 ((1, x = x + 10) or (1, x = x + 20)) ##1
        ((out == -1, x = 0)[*0:1] and 1) ##0 (1, add_kept(x));
  endsequence

  sequence s_joined;
    int x, y;
    valid ##0 (((1, x = d) ##1 1) and (1 ##1 (1, y = d))) ##0
        (1, add_joined(x * 100 + y));
  endsequence

  sequence s_intersected;
    int x, y;
    valid ##0 (((1, x = d) ##1 1) intersect (1 ##1 (1, y = d))) ##0
        (1, add_intersected(x * 100 + y));
  endsequence

  sequence s_add(local inout int n, int v);
    (1, n = n + v);
  endsequence

  sequence s_handed_back;
    int t;
    (valid, t = d) ##1 s_add(t, 5) ##0 (1, add_handed_back(t));
  endsequence

  sequence s_counted;
    int n = 0;
    valid ##1 (1, n = n + 1)[*3] ##0 (1, add_counted(n));
  endsequence

  property p_handed_on;
    int t;
    (valid, t = d) |=> s_add(t, 5);
  endproperty

  sequence s_own_clock;
    int x;
    @(posedge clk) (valid, x = d) ##1 (1, add_clocked(x));
  endsequence

  int start_pass = 0, start_fail = 0;
  int match_pass = 0, match_fail = 0;
  int formal_pass = 0, formal_fail = 0;
  int within_pass = 0, within_fail = 0;
  int handed_on_pass = 0, handed_on_fail = 0;
  int together_pass = 0, together_fail = 0;

  a_start: assert property (p_assigned_at_start)
      start_pass++;
    else
      start_fail++;
  a_match: assert property (@(posedge clk) p_assigned_at_match)
      match_pass++;
    else
      match_fail++;
  a_formal: assert property (@(posedge clk) valid |-> p_formal(d))
      formal_pass++;
    else
      formal_fail++;
  a_within: assert property (@(posedge clk) valid |-> p_within(2))
      within_pass++;
    else
      within_fail++;
  a_handed_on: assert property (@(posedge clk) p_handed_on)
      handed_on_pass++;
    else
      handed_on_fail++;
  a_together: assert property (@(posedge clk) valid |-> p_counts and p_adds)
      together_pass++;
    else
      together_fail++;

  c_noted: cover property (@(posedge clk) s_noted);
  c_either: cover property (@(posedge clk) s_either);
  c_kept: cover property (@(posedge clk) s_kept);
  c_joined: cover property (@(posedge clk) s_joined);
  c_intersected: cover property (@(posedge clk) s_intersected);
  c_handed_back: cover property (@(posedge clk) s_handed_back);
  c_counted: cover property (@(posedge clk) s_counted);
  c_own_clock: cover property (s_own_clock);
  c_first: cover property (@(posedge clk)
      first_match(valid ##[1:2] 1, add_first()));

  // `valid` holds at k = 0, 1, 2, 4, so of the twelve attempts one fails where
  // the property does not hold of one of these four, and every other attempt
  // holds, vacuously where `valid` does not hold.
  function automatic void check_answers(string name, int passes, int fails);
    if (passes !== 11 || fails !== 1)
      $fatal(1, "%s held %0d and failed %0d times, expected 11 and 1", name,
             passes, fails);
  endfunction

  function automatic void check_values(string name, int got[$], int want[$]);
    if (got != want) $fatal(1, "%s noted %p, expected %p", name, got, want);
  endfunction

  final begin
    // The attempt from 4 reads the wrong value at 7.
    check_answers("int x = d; valid |-> ##3 (out == x + 1)", start_pass,
                  start_fail);
    check_answers("(valid, x = d) |-> ##3 (out == x + 1)", match_pass,
                  match_fail);
    check_answers("valid |-> p_formal(d)", formal_pass, formal_fail);
    // `ack` holds at k = 3, 6: within two ticks of the attempts from 1, 2 and
    // 4, and not of the one from 0.
    check_answers("valid |-> p_within(2)", within_pass, within_fail);
    // Each match notes `d`, then twice `d`, in the order written.
    check_values("(valid, x = d, note(x), x = x * 2, note(x))", noted,
                 '{1, 2, 2, 4, 3, 6, 5, 10});
    // Each attempt from k notes d + 10 and d + 20 at k + 1, one from each
    // operand of `or`.
    if (either_sum !== 142 || either_count !== 8)
      $fatal(1, "`or` noted %0d values summing to %0d, expected 8 and 142",
             either_count, either_sum);
    // The same two values reach the `and` a tick later, and its empty left
    // operand passes each on.
    if (kept_sum !== 142 || kept_count !== 8)
      $fatal(1, "`and` kept %0d values summing to %0d, expected 8 and 142",
             kept_count, kept_sum);
    // `x` flows out of the left operand and `y` out of the right one, read a
    // tick apart, and the match they make together is one match.
    check_values("x * 100 + y through `and`", joined, '{102, 203, 304, 506});
    check_values("x * 100 + y through `intersect`", intersected,
                 '{102, 203, 304, 506});
    check_values("t after s_add(t, 5)", handed_back, '{6, 7, 8, 10});
    check_values("n after (1, n = n + 1)[*3]", counted, '{3, 3, 3, 3});
    // The consequent matches wherever it starts, so every attempt holds.
    if (handed_on_pass !== 12 || handed_on_fail !== 0)
      $fatal(1, "(valid, t = d) |=> s_add(t, 5) held %0d and failed %0d times",
             handed_on_pass, handed_on_fail);
    // An attempt begins both sequences at every tick up to the next `ack`, and
    // each time the variables are as they were where the attempt began. So
    // every sequence matches, and no attempt fails.
    if (together_pass !== 12 || together_fail !== 0)
      $fatal(1, "p_counts and p_adds held %0d and failed %0d times",
             together_pass, together_fail);
    check_values("x of a sequence clocked by itself", clocked, '{1, 2, 3, 5});
    if (first_count !== 4)
      $fatal(1, "first_match ran its call %0d times, expected 4", first_count);
    $display("All checks passed");
  end
endmodule
