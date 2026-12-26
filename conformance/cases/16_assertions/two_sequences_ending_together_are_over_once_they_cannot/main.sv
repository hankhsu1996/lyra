// `s1 intersect s2` matches where a match of each, begun at one tick, ends at
// one tick (LRM 16.9.6), and `s1 within s2` is `(1[*0:$] ##1 s1 ##1 1[*0:$])
// intersect s2` (LRM 16.9.10). An attempt fails at the first tick after which no
// further ticks, whatever they bring, give a match (Annex F.5.3.2), so it is
// over as soon as the lengths each side can still take have none in common,
// while both sides could go on alone. Which those are follows from every
// operator a side is made of: a window, a repetition, an operand of an `and`
// that has matched already, and a `first_match`, of which a match that a later
// tick may bring is still the first until an earlier one has come (Annex
// F.5.5).
//
// Each round gives one property one attempt over ticks of its own, and says
// what the attempt comes to and how many ticks after it began.
module Top;
  localparam int P = 27;

  logic clk = 0;
  logic a, b, c, d, e, f;
  logic [P-1:0] go = 0;

  always #5 clk = ~clk;

  int answers[P];
  bit held[P];
  int answered_at[P];

  function automatic void Came(int p, bit holds);
    answers[p]++;
    held[p] = holds;
    answered_at[p] = int'($time);
  endfunction

  default clocking @(posedge clk);
  endclocking

  // The lengths still to come are those past the first `b` and the first `d`.
  assert property (go[0] |->
      (first_match(1 ##[1:$] b) ##2 c)
      intersect (first_match(1 ##[1:$] d) ##1 e))
    Came(0, 1); else Came(0, 0);
  assert property (go[1] |->
      (a ##[1:6] b ##[1:3] c ##1 d) intersect (a ##[1:6] e ##[1:3] f))
    Came(1, 1); else Came(1, 0);
  assert property (go[2] |-> (a ##1 b) within (c ##[3:9] d))
    Came(2, 1); else Came(2, 0);
  // One operand of the `and` has matched while the other is still to.
  assert property (go[3] |->
      ((a ##1 b) and (e ##3 d)) intersect (e ##3 f))
    Came(3, 1); else Came(3, 0);
  assert property (go[4] |->
      ((a ##[1:2] b) and (a ##[1:2] c)) intersect (a ##2 d))
    Came(4, 1); else Came(4, 0);
  // Any two of the three have a length in common, and the three have none.
  assert property (go[5] |->
      ((1 ##[1:2] b) intersect (1 ##[2:3] c))
      intersect ((1 ##1 d) or (1 ##3 d)))
    Came(5, 1); else Came(5, 0);
  assert property (go[6] |-> (b[->1] ##1 c) intersect (a ##[1:4] d))
    Came(6, 1); else Came(6, 0);
  assert property (go[7] |-> (a ##1 b)[*1:$] intersect (c ##4 d))
    Came(7, 1); else Came(7, 0);
  assert property (go[8] |-> (a ##1 b)[*1:$] intersect (c ##[2:3] d))
    Came(8, 1); else Came(8, 0);
  assert property (go[9] |->
      strong(first_match(a ##[1:2] b) intersect (a ##2 c)))
    Came(9, 1); else Came(9, 0);
  // Something begun at several ticks inside a side, and the whole begun so.
  assert property (go[10] |->
      (a ##[1:2] first_match(b ##[1:3] c)) intersect (a ##4 d))
    Came(10, 1); else Came(10, 0);
  assert property (go[11] |->
      a ##[1:2] ((b ##[1:3] c) intersect (d ##2 e)))
    Came(11, 1); else Came(11, 0);
  assert property (go[12] |->
      (first_match(a ##[1:1000] b) ##1 c) intersect (a ##[500:1500] d))
    Came(12, 1); else Came(12, 0);
  // One side ends at the tick it begins at, whatever the other goes on to.
  assert property (go[13] |-> ##[1:2] ((a ##[0:2] b) intersect c))
    Came(13, 1); else Came(13, 0);

  // A part that no ticks at all give a match is over before it begins, so what
  // it is an alternative of waits for the other one alone.
  assert property (go[14] |->
      (a ##[1:$] (b intersect (c ##2 d))) or (a ##2 e))
    Came(14, 1); else Came(14, 0);
  // Every length of one side is even and that of the other is odd.
  assert property (go[15] |->
      (a ##[1:$] ((a ##1 b)[*1:$] intersect c[*3])) or (a ##2 e))
    Came(15, 1); else Came(15, 0);
  assert property (go[16] |->
      (a ##[1:$] first_match((b ##3 c) within (d ##[1:2] f))) or (a ##2 e))
    Came(16, 1); else Came(16, 0);
  property never_with_a_value;
    bit x;
    go[17] |->
        ((a, x = b) ##[1:$] ((c, x = d) intersect f[*2]) ##1 (x == e))
        or (a ##2 e);
  endproperty
  assert property (never_with_a_value) Came(17, 1); else Came(17, 0);
  // Where the part may be left out, only that is waited for.
  property left_out_after_a_value;
    bit x;
    go[18] |->
        (a, x = b) ##[1:2] ((c, x = d) intersect f[*2])[*0:1] ##1 (x == e);
  endproperty
  assert property (left_out_after_a_value) Came(18, 1); else Came(18, 0);
  assert property (
      (go[19] && a) ##0 (b or (1 ##[1:$] (b intersect (c ##2 d)))) |=> e)
    Came(19, 1); else Came(19, 0);
  // A text long enough that only its lengths, and never the ticks one by one,
  // can tell.
  assert property (go[20] |->
      (a ##[1:$] ((a ##999999 b)[*3:1000] intersect (c ##2 d))) or (a ##2 e))
    Came(20, 1); else Came(20, 0);

  // The same of sequences that give a local variable a value, of which several
  // can be in flight in one attempt.
  property windows_after_a_value;
    bit x;
    go[21] |->
        (a ##[1:3] (b, x = c) ##[1:2] (d == x)) intersect (a ##2 e);
  endproperty
  assert property (windows_after_a_value) Came(21, 1); else Came(21, 0);
  // Which lengths are left hangs on how many repetitions are done.
  property repetitions_with_a_value;
    bit x;
    go[22] |->
        ((b, x = c) ##[1:2] (d == x))[*2:3] intersect (e ##8 f);
  endproperty
  assert property (repetitions_with_a_value) Came(22, 1); else Came(22, 0);
  property contained_with_a_value;
    bit x;
    go[23] |-> ((b, x = c) ##[1:4] (d == x)) within (a ##[2:3] e);
  endproperty
  assert property (contained_with_a_value) Came(23, 1); else Came(23, 0);
  property pair_in_a_pair_with_a_value;
    bit x;
    go[24] |->
        (((a ##[1:3] (b, x = c) ##1 (d == x)) intersect (a ##[2:4] e)) ##2 1)
        intersect (a ##4 f);
  endproperty
  assert property (pair_in_a_pair_with_a_value) Came(24, 1); else Came(24, 0);
  property first_match_with_a_value;
    bit x;
    go[25] |->
        (first_match(a ##[1:3] (b, x = c)) ##[1:2] (d == x))
        intersect (a ##5 e);
  endproperty
  assert property (first_match_with_a_value) Came(25, 1); else Came(25, 0);
  property both_with_a_value;
    bit x;
    go[26] |->
        (((a ##[1:2] (b, x = c)) and (a ##[1:4] d)) ##1 (e == x))
        intersect (a ##3 f);
  endproperty
  assert property (both_with_a_value) Came(26, 1); else Came(26, 0);

  function automatic bit Has(string tick, string name);
    for (int i = 0; i < tick.len(); i++) if (tick[i] == name[0]) return 1;
    return 0;
  endfunction

  // What holds at each tick from the one the attempt begins at.
  task automatic Round(int p, string ticks[$], bit holds, int after);
    int earlier = answers[p];
    int began;
    foreach (ticks[k]) begin
      a = Has(ticks[k], "a");
      b = Has(ticks[k], "b");
      c = Has(ticks[k], "c");
      d = Has(ticks[k], "d");
      e = Has(ticks[k], "e");
      f = Has(ticks[k], "f");
      go = 0;
      go[p] = k == 0;
      @(posedge clk);
      if (k == 0) began = int'($time);
      @(negedge clk);
    end
    if (answers[p] != earlier + 1) begin
      $fatal(1, "property %0d: %0d answers", p, answers[p] - earlier);
    end
    if (held[p] != holds || answered_at[p] - began != 10 * after) begin
      $fatal(1, "property %0d: held %0d after %0d ticks, expected %0d after %0d",
             p, held[p], (answered_at[p] - began) / 10, holds, after);
    end
  endtask

  // `first`, then nothing until `rest`, `quiet` ticks after it.
  function automatic void Apart(
      string first, int quiet, string rest[$], output string ticks[$]);
    ticks = '{first};
    repeat (quiet - 1) ticks.push_back("");
    ticks = {ticks, rest};
  endfunction

  initial begin
    string ticks[$];
    // An attempt whose `go` is low passes vacuously, which is no answer here.
    $assertvacuousoff(0);

    Round(0, '{"", "", "", "", "", "bd", "", ""}, 0, 5);
    Round(0, '{"", "", "b", "d", "ce"}, 1, 4);

    Round(1, '{"a", "be", "c", "df"}, 1, 3);
    Round(1, '{"a", "b", "", "", "c", "e", "d", "f"}, 0, 6);
    Round(1, '{"a", "", "", "", "", "", "be", "", "c", "df"}, 1, 9);

    Round(2, '{"c", "", "", "", "", "", "", "", "", ""}, 0, 8);
    Round(2, '{"c", "", "", "", "", "", "", "", "a", "bd"}, 1, 9);
    Round(2, '{"c", "a", "b", "", "d"}, 1, 4);

    Round(3, '{"ae", "b", "", "df"}, 1, 3);
    Round(4, '{"a", "bc", "d"}, 0, 2);
    Round(4, '{"a", "b", "cd"}, 1, 2);
    Round(5, '{"", "b", "bcd", "cd"}, 0, 0);

    Round(6, '{"a", "", "b", "cd"}, 1, 3);
    Round(6, '{"a", "", "", "", ""}, 0, 3);
    Round(6, '{"ab", "d"}, 0, 1);

    Round(7, '{"ac", "b", "a", "b", "ad"}, 0, 0);
    Round(8, '{"ac", "b", "ad", "bd"}, 1, 3);

    Round(9, '{"a", "", "bc"}, 1, 2);
    Round(9, '{"a", "b", "bc"}, 0, 1);

    Round(10, '{"a", "b", "bc", "", "cd"}, 1, 4);
    Round(10, '{"a", "b", "bc", "c", "d"}, 0, 3);
    Round(11, '{"a", "b", "bd", "", "ce"}, 1, 4);
    Round(11, '{"a", "bd", "bd", "", "", ""}, 0, 4);

    Apart("a", 600, '{"b", "cd"}, ticks);
    Round(12, ticks, 1, 601);
    Apart("a", 100, '{"b", "cd", ""}, ticks);
    Round(12, ticks, 0, 100);

    Round(13, '{"", "ac", "abc"}, 1, 2);
    Round(13, '{"", "ac", "b"}, 0, 2);

    for (int p = 14; p <= 17; p++) begin
      Round(p, '{"a", "abcdf", "bcdf", "bcdf"}, 0, 2);
      Round(p, '{"a", "abcdf", "bcdef", "bcdf"}, 1, 2);
    end
    // `(a ##[0:1] 1) ##1 (x == e)`, `x` being the first `b`.
    Round(18, '{"ab", "cdf", "cdf", "cdf"}, 0, 2);
    Round(18, '{"ab", "cdf", "cdef", "cdf"}, 1, 2);
    Round(18, '{"ab", "cdef"}, 1, 1);
    Round(19, '{"ab", "bcdef", "bcd", "bcd"}, 1, 1);
    Round(19, '{"ab", "bcd", "bcd", "bcd"}, 0, 1);
    Round(20, '{"a", "acd", "bcd", "bcd"}, 0, 2);
    Round(20, '{"a", "acd", "bcde", "bcd"}, 1, 2);

    // With no `b` yet the shortest match left takes three ticks.
    Round(21, '{"a", "", "be", "", "", ""}, 0, 1);
    Round(21, '{"a", "bc", "de", "", "", ""}, 1, 2);
    // Three repetitions of two ticks each are the only way to eight.
    Round(22, '{"be", "", "bd", "", "", "", "", "", "f"}, 0, 2);
    Round(22, '{"be", "", "", "b", "", "", "b", "", "f"}, 1, 8);
    Round(22, '{"be", "", "", "b", "", "bd", "", "", "f"}, 0, 5);
    Round(23, '{"a", "", "", "e", "", ""}, 0, 2);
    Round(23, '{"abc", "", "de", "", "", ""}, 1, 2);
    // The one inside has to end two ticks before the end.
    Round(24, '{"a", "", "b", "de", "", "f"}, 0, 1);
    Round(24, '{"a", "bc", "de", "", "f", ""}, 1, 4);
    Round(25, '{"a", "b", "d", "", "", "e"}, 0, 1);
    Round(25, '{"a", "", "", "bc", "", "de"}, 1, 5);
    // The side with a match waits for the other alone.
    Round(26, '{"a", "b", "", "d", "", ""}, 0, 2);
    Round(26, '{"a", "bc", "d", "ef", "", ""}, 1, 3);

    $display("All checks passed");
    $finish;
  end
endmodule
