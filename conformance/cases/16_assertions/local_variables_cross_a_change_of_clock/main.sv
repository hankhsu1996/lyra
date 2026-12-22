// A local variable set under one clock is read under another as the same
// attempt left it (LRM 16.10, 16.13.7). One given a value where it is declared
// takes it at the first tick of the clock the property declaring it begins
// with, from where that property is reached; where the property begins with two
// clocks there is a copy for each, set at that clock's own first tick (LRM
// 16.13.7). A formal that is a local variable is set the same way.
module Top;
  localparam int LAST = 5;

  // Step k is at time 10k + 10, and what it reads is written five units before.
  // `x` is 10k + 3 there, so a value of it names the step it was read at.
  localparam bit [0:LAST] C1 = 6'b1010_10;
  localparam bit [0:LAST] C2 = 6'b0101_01;

  bit c1, c2;
  int k, x, y;

  initial begin
    #5;
    for (int at = 0; at <= LAST; at++) begin
      k = at;
      x = 10 * at + 3;
      // What `x` was a step before, but at step 3.
      y = at == 3 ? 0 : 10 * at - 7;
      #5 c1 = C1[at];
      c2 = C2[at];
      #1 c1 = 0;
      c2 = 0;
      #4;
    end
    $finish;
  end

  string seen[string];
  function automatic void note(string form, string verdict);
    if (!seen.exists(form)) seen[form] = "";
    seen[form] = {seen[form], $sformatf("%0d%s ", k, verdict)};
  endfunction

  function automatic void check(string form, string want);
    if (!seen.exists(form)) $fatal(1, "%s was never decided", form);
    if (seen[form] != want)
      $fatal(1, "%s was decided at %s, expected %s", form, seen[form], want);
  endfunction

  property each;
    int v;
    @(posedge c1) (1, v = x) |=> @(posedge c2) y == v;
  endproperty
  // Three attempts, each with a value of its own.
  a_each: assert property (each) note("each", "p"); else note("each", "f");

  property kept;
    int v;
    @(posedge c1) (1, v = x) ##1 @(posedge c2) 1 ##1 (1, v = v + 1) ##1
        @(posedge c1) v == 4;
  endproperty

  property one_leading_clock;
    int v = x;
    @(posedge c2) ##1 v == 13;
  endproperty
  property two_leading_clocks;
    int v = x;
    (@(posedge c1) v == 3) and (@(posedge c2) v == 13);
  endproperty
  property two_among_three;
    int v = x;
    ((@(posedge c1) v == 3) and (@(posedge c2) v == 13)) or
        (@(posedge c2) v == 3);
  endproperty
  property neither_of_two;
    int v = x;
    not ((@(posedge c1) v == 13) or (@(posedge c2) v == 3));
  endproperty
  sequence in_a_sequence;
    int v = x;
    @(posedge c2) 1 ##1 v == 13;
  endsequence
  property before_an_implication;
    int v = x;
    v == 23 |=> v == 23;
  endproperty
  property before_an_operator;
    int v = x;
    nexttime v == 23;
  endproperty
  property before_a_condition;
    int v = x;
    if (v == 23) 1 else 0;
  endproperty
  property formal(local input int v);
    @(posedge c2) ##1 v == 13;
  endproperty
  property down(local input int n);
    @(posedge c2) n > 0 and (1 |=> down(n - 1));
  endproperty

  // One attempt each, begun at the first tick of its leading clock.
  initial begin
    assert property (kept) note("kept", "p"); else note("kept", "f");
    assert property (@(posedge c1) 1 |-> one_leading_clock)
      note("one leading clock", "p"); else note("one leading clock", "f");
    assert property (@(posedge c1) 1 |-> two_leading_clocks)
      note("two leading clocks", "p"); else note("two leading clocks", "f");
    assert property (@(posedge c1) 1 |-> two_among_three)
      note("two among three", "p"); else note("two among three", "f");
    assert property (@(posedge c1) 1 |-> neither_of_two)
      note("neither of two", "p"); else note("neither of two", "f");
    assert property (@(posedge c1) 1 |-> in_a_sequence)
      note("a sequence", "p"); else note("a sequence", "f");
    assert property (@(posedge c1) 1 |-> formal(x))
      note("a formal", "p"); else note("a formal", "f");
    assert property (@(posedge c1) 1 |-> down(2))
      note("recursive", "p"); else note("recursive", "f");
  end

  // From step 1, the first clock's first tick is at 2, where `x` is 23.
  initial begin
    assert property (@(posedge c2) 1 |-> @(posedge c1) before_an_implication)
      note("an implication", "p"); else note("an implication", "f");
    assert property (@(posedge c2) 1 |-> @(posedge c1) before_an_operator)
      note("an operator", "p"); else note("an operator", "f");
    assert property (@(posedge c2) 1 |-> @(posedge c1) before_a_condition)
      note("a condition", "p"); else note("a condition", "f");
  end

  final begin
    // Set at 0, 2 and 4, and read at 1, 3 and 5, where `y` is 3, 0 and 43.
    check("each", "1p 3f 5p ");
    check("kept", "4p ");
    // Set at step 1, not at step 0 where the property was reached.
    check("one leading clock", "3p ");
    check("two leading clocks", "1p ");
    check("two among three", "1p ");
    check("neither of two", "1p ");
    check("a sequence", "3p ");
    check("a formal", "3p ");
    // 2, 1 and 0 at the second clock's ticks at 1, 3 and 5.
    check("recursive", "5f ");
    check("an implication", "4p ");
    check("an operator", "4p ");
    check("a condition", "2p ");
    $display("All checks passed");
  end
endmodule
