// A clocking event flows into the operands of what it is written over, into an
// instance among them, until another replaces it, and never out of the
// parentheses, the instance or the clocking block it is written in (LRM 16.13.3,
// 16.16). A sampled value function counts the ticks of the clock that flows to
// it (LRM 16.9.3), and an attempt begins at the clock the property begins with,
// which need not be the one written or inherited outermost (LRM 16.16.1).
module Top;
  localparam int LAST = 5;

  // Step k is at time 10k + 10, and what it reads is written five units before.
  localparam bit [0:LAST] C1 = 6'b1010_10;
  localparam bit [0:LAST] C2 = 6'b0101_01;
  localparam bit [0:LAST] C3 = 6'b0001_00;
  localparam bit [0:LAST] D  = 6'b0010_10;
  localparam bit [0:LAST] E  = 6'b1000_00;
  localparam bit [0:LAST] Q  = 6'b1011_00;
  localparam bit [0:LAST] R  = 6'b1101_00;

  bit c1, c2, c3, d, e, q, r;
  int k;

  initial begin
    #5;
    for (int at = 0; at <= LAST; at++) begin
      k = at;
      d = D[at];
      e = E[at];
      q = Q[at];
      r = R[at];
      #5 c1 = C1[at];
      c2 = C2[at];
      c3 = C3[at];
      #1 c1 = 0;
      c2 = 0;
      c3 = 0;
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

  default clocking @(posedge c3); endclocking

  clocking cb @(posedge c2);
    sequence held;
      1 ##1 d;
    endsequence
    property dropped;
      1 |=> !d;
    endproperty
  endclocking

  sequence unclocked;
    1 ##1 d;
  endsequence
  sequence own_clock(answer);
    @(posedge c2) 1 ##1 answer;
  endsequence

  // Each instance after the first stands under the second clock (LRM 16.12.17).
  property follows;
    r and (1 |=> @(posedge c2) follows);
  endproperty
  property never_falls;
    (r || !$past(r)) and (1 |=> @(posedge c2) never_falls);
  endproperty

  // One attempt each, begun at the first tick of its leading clock.
  initial begin
    assert property (@(posedge c1) (1 ##1 (@(posedge c2) 1)) |=> d)
      note("past parentheses", "p"); else note("past parentheses", "f");
    assert property (@(posedge c1) 1 ##1 @(posedge c2) 1 |=> d)
      note("past no parentheses", "p"); else note("past no parentheses", "f");
    assert property (@(posedge c1) 1 ##1 @(posedge c2) (1) #=# d)
      note("past a followed-by", "p"); else note("past a followed-by", "f");
    assert property (
        @(posedge c1) 1 ##1 @(posedge c2) 1 ##1 @(posedge c1) 1 |=> d)
      note("back and past", "p"); else note("back and past", "f");
    assert property (@(posedge c1) 1 ##1 @(posedge c2) 1 |-> ##1 $past(q))
      note("$past after it", "p"); else note("$past after it", "f");
    assert property (@(posedge c1) 1 |-> (@(posedge c2) 1) and e)
      note("beside parentheses", "p"); else note("beside parentheses", "f");
    assert property (@(posedge c1) 1 |-> @(posedge c2) unclocked)
      note("into an instance", "p"); else note("into an instance", "f");
    assert property (@(posedge c1) unclocked)
      note("one clock", "p"); else note("one clock", "f");
    assert property (@(posedge c1) 1 |-> own_clock(d))
      note("an instance's own", "p"); else note("an instance's own", "f");
    assert property (@(posedge c1) 1 ##1 own_clock(1) |=> d)
      note("past an instance", "p"); else note("past an instance", "f");
    assert property (@(posedge c1) 1 |-> cb.held)
      note("a clocking block's sequence", "p");
      else note("a clocking block's sequence", "f");
    assert property (@(posedge c1) 1 |=> cb.dropped)
      note("a clocking block's property", "p");
      else note("a clocking block's property", "f");
  end

  initial begin
    assert property (@(posedge c2) @(posedge c1) 1 ##1 d)
      note("written over at once", "p"); else note("written over at once", "f");
    assert property (@(posedge c1) 1 |-> @(posedge c2) @(posedge c1) e)
      note("written over inside", "p"); else note("written over inside", "f");
    assert property (@(posedge c1) 1 ##2 (@(posedge c1) d))
      note("the same event", "p"); else note("the same event", "f");
    assert property ((@(posedge c1) 1) |-> (@(posedge c2) d))
      note("no use of the default", "p");
      else note("no use of the default", "f");
    assert property ((@(posedge c1) 1 ##1 1) |-> d)
      note("the default after it", "p"); else note("the default after it", "f");
    assert property (@(posedge c1) follows)
      note("recursive", "p"); else note("recursive", "f");
    assert property (@(posedge c1) never_falls)
      note("recursive past", "p"); else note("recursive past", "f");
  end

  initial begin
    assert property (@(posedge c1) 1 |-> @(posedge c2) ##1 $rose(q))
      note("$rose", "p"); else note("$rose", "f");
    assert property (@(posedge c1) 1 |-> @(posedge c2) ##1 $past(q))
      note("$past", "p"); else note("$past", "f");
    // The action block's own counts the leading clock (LRM 16.9.3), which ticked
    // at step 0, where the default one had not ticked at all.
    assert property ((@(posedge c1) 1) |-> (@(posedge c2) 1))
      note("$past in an action", $past(q) ? "p" : "f");
  end

  assert property ((@(posedge c1) e) |-> d)
    note("the default after every tick", "p");
    else note("the default after every tick", "f");

  final begin
    // The first clock ticks at 0, 2 and 4, where `d` is 0, 1 and 1, and the
    // second at 1, 3 and 5, where it is 0.
    check("past parentheses", "2p ");
    // The antecedent ends at the second clock's 1, and that clock flows on.
    check("past no parentheses", "3f ");
    check("past a followed-by", "3f ");
    check("back and past", "4p ");
    check("$past after it", "3f ");
    // `e` holds at step 0 alone.
    check("beside parentheses", "1p ");
    check("into an instance", "3f ");
    check("one clock", "2p ");
    check("an instance's own", "3f ");
    check("past an instance", "4p ");
    check("a clocking block's sequence", "3f ");
    check("a clocking block's property", "3p ");
    check("written over at once", "2p ");
    check("written over inside", "0p ");
    check("the same event", "4p ");
    check("no use of the default", "1f ");
    // The first match ends at 2, and the default clock ticks at 3.
    check("the default after it", "3f ");
    // `e` holds at step 0 alone, so what begins at 2 and at 4 is over there.
    check("the default after every tick", "2p 3f 4p ");
    // `r` is read at 0, and then at the second clock's 1, 3 and 5: 1, 1, 1, 0.
    check("recursive", "5f ");
    check("recursive past", "5f ");
    // At step 3 the second clock last ticked at 1, where `q` was 0, and the
    // first at 2, where it was 1.
    check("$rose", "3p ");
    check("$past", "3f ");
    check("$past in an action", "1p ");
    $display("All checks passed");
  end
endmodule
