// An assertion statement of any kind, wherever it stands, takes a property of
// more than one clock (LRM 16.13, 16.14), and a clock of one is any clocking
// event: an edge, one with an `iff` qualifier, a list of events, a named event,
// and a clocking block's (LRM 9.4.2, 14.10, 15.5). An `expect` waits for the
// property's answer whichever clock settles it (LRM 16.17).
module Top;
  localparam int LAST = 7;

  // Step k is at time 10k + 10, and what it reads is written five units before.
  // Both clocks tick at step 4.
  localparam bit [0:LAST] C1 = 8'b1010_1010;
  localparam bit [0:LAST] C2 = 8'b0101_1101;
  localparam bit [0:LAST] C3 = 8'b0010_0000;
  localparam bit [0:LAST] B  = 8'b0001_0101;
  localparam bit [0:LAST] OFF = 8'b0000_0010;

  bit c1, c2, c3, b, off, enabled;
  event second;
  int k;

  clocking cb @(posedge c2);
  endclocking

  initial begin
    #5;
    for (int at = 0; at <= LAST; at++) begin
      k = at;
      b = B[at];
      enabled = at >= 3;
      #2 off = OFF[at];
      #1 off = 0;
      #2 c1 = C1[at];
      c2 = C2[at];
      c3 = C3[at];
      if (C2[at]) ->second;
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

  a_assert: assert property (@(posedge c1) 1 |-> @(posedge c2) b)
      note("assert", "p"); else note("assert", "f");
  a_assume: assume property (@(posedge c1) 1 |-> @(posedge c2) b)
      note("assume", "p"); else note("assume", "f");
  a_cover: cover property (@(posedge c1) 1 ##1 @(posedge c2) b)
      note("cover", "p");
  // `off` rises and falls between steps 5 and 6, where no tick reads it, while
  // the attempt begun at step 4 is waiting for the tick at 7.
  a_disable: assert property (
      @(posedge c1) disable iff (off) 1 |-> @(posedge c2) ##2 b)
      note("disable iff", "p"); else note("disable iff", "f");

  always @(posedge c1) begin
    automatic int from = k;
    a_procedural: assert property (1 |-> @(posedge c2) b && from != 2)
      note("procedural", "p"); else note("procedural", "f");
  end

  initial begin
    assert property (@(posedge c1) 1 |-> @(posedge c2 iff enabled) b)
      note("iff", "p"); else note("iff", "f");
    assert property (@(posedge c1) 1 |-> @(posedge c2 or posedge c3) ##1 !b)
      note("a list", "p"); else note("a list", "f");
    assert property (@(posedge c1) 1 |-> @(second) ##1 b)
      note("a named event", "p"); else note("a named event", "f");
    assert property (@(posedge c1) 1 |-> @(cb) ##1 b)
      note("a clocking block", "p"); else note("a clocking block", "f");
  end

  initial begin
    expect (@(posedge c1) 1 ##1 @(posedge c2) !b ##1 @(posedge c1) 1)
      note("expect", "p"); else note("expect", "f");
    note("after it", "p");
    // Reached at step 2, so it begins at the tick at 4, where both clocks tick.
    expect (@(posedge c1) 1 |-> @(posedge c2) b)
      note("expect at one step", "p"); else note("expect at one step", "f");
    expect (@(posedge c1) 1 |=> @(posedge c2) b)
      note("expect again", "p"); else note("expect again", "f");
  end

  final begin
    // From 0, 2, 4 and 6 the second clock first ticks at 1, 3, 4 and 7.
    check("assert", "1f 3p 4f 7p ");
    check("assume", "1f 3p 4f 7p ");
    // From the step after each, at 1, 3, 5 and 7.
    check("cover", "3p 5p 7p ");
    // From 0 the third tick is at 4, and from 2 at 5; the attempt from 4 is
    // withdrawn, and the one from 6 waits when the run ends.
    check("disable iff", "4f 5p 7p ");
    // The attempt queued at step 2 reads what `from` was there.
    check("procedural", "1f 3f 4f 7p ");
    check("iff", "3p ");
    check("a list", "2p ");
    check("a named event", "3p ");
    check("a clocking block", "3p ");
    check("expect", "2p ");
    check("after it", "2p ");
    check("expect at one step", "4f ");
    check("expect again", "7p ");
    $display("All checks passed");
  end
endmodule
