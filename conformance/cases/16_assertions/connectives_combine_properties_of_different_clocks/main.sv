// A Boolean combination of properties of different clocks evaluates every
// operand from the step the combination is reached at, each at its own clock's
// ticks, and combines their answers; the operands share a start and nothing
// else (LRM 16.13.2). A combination is decided at the first step the answers it
// has so far decide it at.
module Top;
  localparam int LAST = 5;

  // Step k is at time 10k + 10. The left operand below is decided at the first
  // clock's third tick, step 3, and the right one at the second clock's second
  // tick, step 2.
  localparam bit [0:LAST] C1 = 6'b1101_01;
  localparam bit [0:LAST] C2 = 6'b1010_10;

  bit c1, c2;
  int k;

  initial begin
    #5;
    for (int at = 0; at <= LAST; at++) begin
      k = at;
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

  property left(bit answer);
    @(posedge c1) ##2 answer;
  endproperty
  property right(bit answer);
    @(posedge c2) ##1 answer;
  endproperty

  // One attempt each, begun at step 0, where both clocks tick.
  initial begin
    assert property (@(posedge c1) 1 |-> left(1) and right(1))
      note("1 and 1", "p"); else note("1 and 1", "f");
    assert property (@(posedge c1) 1 |-> left(1) and right(0))
      note("1 and 0", "p"); else note("1 and 0", "f");
    assert property (@(posedge c1) 1 |-> left(0) or right(1))
      note("0 or 1", "p"); else note("0 or 1", "f");
    assert property (@(posedge c1) 1 |-> left(0) or right(0))
      note("0 or 0", "p"); else note("0 or 0", "f");
    assert property (@(posedge c1) 1 |-> left(1) implies right(1))
      note("1 implies 1", "p"); else note("1 implies 1", "f");
    assert property (@(posedge c1) 1 |-> left(1) implies right(0))
      note("1 implies 0", "p"); else note("1 implies 0", "f");
    assert property (@(posedge c1) 1 |-> left(0) implies right(0))
      note("0 implies 0", "p"); else note("0 implies 0", "f");
    assert property (@(posedge c1) 1 |-> left(1) iff right(1))
      note("1 iff 1", "p"); else note("1 iff 1", "f");
    assert property (@(posedge c1) 1 |-> left(0) iff right(1))
      note("0 iff 1", "p"); else note("0 iff 1", "f");
    assert property (@(posedge c1) 1 |-> not right(0))
      note("not 0", "p"); else note("not 0", "f");
    // What a clock change leads to is a property like any other, a combination
    // of two more clock changes included.
    assert property (
        @(posedge c1) 1 |=> (left(1) or right(0)) and not left(0))
      note("nested", "p"); else note("nested", "f");
  end

  final begin
    check("1 and 1", "3p ");
    check("1 and 0", "2f ");
    check("0 or 1", "2p ");
    check("0 or 0", "3f ");
    check("1 implies 1", "2p ");
    check("1 implies 0", "3f ");
    check("0 implies 0", "3p ");
    check("1 iff 1", "3p ");
    check("0 iff 1", "3f ");
    check("not 0", "2p ");
    // From step 1 the first clock's third tick is step 5.
    check("nested", "5p ");
    $display("All checks passed");
  end
endmodule
