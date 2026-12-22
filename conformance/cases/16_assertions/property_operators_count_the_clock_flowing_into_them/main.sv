// An operator that moves through time counts the ticks of the clock in force
// where it is written, whatever clock its operand is written under: the operand
// is evaluated from each of those ticks on, at its own clock's first tick from
// there (LRM 16.13.2, Annex F.5.1.2). Where such an operator is reached at a
// step its clock does not tick in, it begins at that clock's next tick.
//
// A synchronous abort reads its condition at the ticks of the clock in force
// where it is written, and an asynchronous one at every time step, whichever
// clock the property under it has (LRM 16.12.14).
module Top;
  localparam int LAST = 7;

  // Step k is at time 10k + 10, and what it reads is written five units before.
  // Step 5 has a tick of neither clock.
  localparam bit [0:LAST] C1 = 8'b1010_1010;
  localparam bit [0:LAST] C2 = 8'b0101_1001;
  localparam bit [0:LAST] B  = 8'b0001_0001;
  localparam bit [0:LAST] D  = 8'b0001_0000;
  localparam bit [0:LAST] A  = 8'b0010_0000;
  localparam bit [0:LAST] G  = 8'b1001_1000;
  localparam bit [0:LAST] H  = 8'b0001_1000;
  localparam bit [0:LAST] M  = 8'b0000_0100;

  bit c1, c2, a, b, d, g, h, m;
  int k;

  initial begin
    #5;
    for (int at = 0; at <= LAST; at++) begin
      k = at;
      a = A[at];
      b = B[at];
      d = D[at];
      g = G[at];
      h = H[at];
      m = M[at];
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

  // Each stands in an initial procedure, so it has one attempt, begun at the
  // first tick of its leading clock (LRM 16.14.6).
  initial begin
    assert property (@(posedge c1) nexttime @(posedge c2) b)
      note("nexttime", "p"); else note("nexttime", "f");
    assert property (@(posedge c1) nexttime[2] @(posedge c2) b)
      note("nexttime[2]", "p"); else note("nexttime[2]", "f");
    assert property (@(posedge c1) always @(posedge c2) !d)
      note("always", "p"); else note("always", "f");
    assert property (@(posedge c1) s_always[0:1] @(posedge c2) !b)
      note("s_always", "p"); else note("s_always", "f");
    assert property (@(posedge c1) s_eventually @(posedge c2) b)
      note("s_eventually", "p"); else note("s_eventually", "f");
    assert property (
        @(posedge c1) (@(posedge c2) !b) until (@(posedge c2) d))
      note("until", "p"); else note("until", "f");
    assert property (
        @(posedge c1) (@(posedge c2) !b) until_with (@(posedge c2) d))
      note("until_with", "p"); else note("until_with", "f");
  end

  // The first tick of the second clock is at step 1, so each of these reaches
  // an operator of the first clock at a step it does not tick in.
  initial begin
    assert property (@(posedge c2) 1 |-> @(posedge c1) if (a) 1 else 0)
      note("if from another clock", "p");
      else note("if from another clock", "f");
    assert property (@(posedge c2) 1 |-> @(posedge c1) nexttime g)
      note("nexttime from another clock", "p");
      else note("nexttime from another clock", "f");
    assert property (@(posedge c2) 1 |-> @(posedge c1) s_always[0:1] a)
      note("s_always from another clock", "p");
      else note("s_always from another clock", "f");
    assert property (@(posedge c2) 1 |-> @(posedge c1) a until g)
      note("until from another clock", "p");
      else note("until from another clock", "f");
  end

  initial begin
    assert property (
        @(posedge c1) sync_accept_on (h) 1 |-> @(posedge c2) ##2 0)
      note("sync at the first clock", "p");
      else note("sync at the first clock", "f");
    assert property (
        @(posedge c1) 1 |-> @(posedge c2) sync_accept_on (h) ##2 0)
      note("sync at the second clock", "p");
      else note("sync at the second clock", "f");
    assert property (
        @(posedge c1) sync_reject_on (h) 1 |-> @(posedge c2) ##1 1)
      note("sync reject", "p"); else note("sync reject", "f");
    assert property (
        @(posedge c1) accept_on (m) 1 |-> @(posedge c2) ##3 0)
      note("async", "p"); else note("async", "f");
    assert property (
        @(posedge c1) sync_accept_on (m) 1 |-> @(posedge c2) ##3 0)
      note("sync between ticks", "p"); else note("sync between ticks", "f");
  end

  final begin
    // The next tick of the first clock is at 2, and the second's from there at
    // 3, where `b` holds; two ticks on is 4, where both tick and it does not.
    check("nexttime", "3p ");
    check("nexttime[2]", "4f ");
    // From 0 the operand is read at 1 and from 2 at 3, where `b` and `d` hold.
    check("always", "3f ");
    check("s_always", "3f ");
    check("s_eventually", "3p ");
    // At the second tick the right operand holds at 3 and the left does not.
    check("until", "3p ");
    check("until_with", "3f ");
    // The first clock's ticks from step 1 on are at 2, 4 and 6.
    check("if from another clock", "2p ");
    check("nexttime from another clock", "4p ");
    check("s_always from another clock", "4f ");
    check("until from another clock", "4p ");
    // The second clock ticks at 1, 3, 4 and 7, so `##2 0` fails at 4. `h` holds
    // at 3 and 4; the first clock ticks at 4 alone of those, and an abort in
    // the step the operand would fail in comes first.
    check("sync at the first clock", "4p ");
    check("sync at the second clock", "3p ");
    // `##1 1` holds at 3, where `h` holds and the first clock does not tick.
    check("sync reject", "3p ");
    // `m` holds at step 5 alone, where neither clock ticks, and `##3 0` fails at
    // the tick at 7.
    check("async", "5p ");
    check("sync between ticks", "7f ");
    $display("All checks passed");
  end
endmodule
