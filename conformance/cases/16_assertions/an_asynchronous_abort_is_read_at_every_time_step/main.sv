// An asynchronous abort reads its condition, as sampled, at every time step from
// the one its property begins at, whether or not a clock ticks there (LRM
// 16.12.14). Where the clock changes, `|=>` and `#=#` begin what follows at the
// next time step, so an abort there is read from that step on, before the clock
// of the property under it ticks; under one clock they begin it at the next tick
// (LRM 16.13.1, Annex F.3.4.3.3). Of two nested aborts whose conditions hold at
// one time step the outer decides, whichever kind each is.
module Top;
  bit c1, c2, at_tick, after_tick, between, late, late_too;

  // What each step samples is what was written before it, so
  //   `at_tick` holds at 10 alone, `after_tick` at 10 and 11, `between` at 20
  //   alone, and `late` and `late_too` from 50 on.
  // The first clock ticks at 10 and 50, and the second at 30.
  initial begin
    #5 at_tick = 1;
    after_tick = 1;
    #5 c1 = 1;
    at_tick = 0;
    #1 c1 = 0;
    after_tick = 0;
    #4 between = 1;
    #5 between = 0;
    #10 c2 = 1;
    #1 c2 = 0;
    #14 late = 1;
    late_too = 1;
    #5 c1 = 1;
    #1 c1 = 0;
    #9 $finish;
  end

  string seen[string];
  function automatic void note(string form, string verdict);
    if (!seen.exists(form)) seen[form] = "";
    seen[form] = {seen[form], $sformatf("%0d%s ", $time, verdict)};
  endfunction

  function automatic void check(string form, string want);
    if (!seen.exists(form)) $fatal(1, "%s was never decided", form);
    if (seen[form] != want)
      $fatal(1, "%s was decided at %s, expected %s", form, seen[form], want);
  endfunction

  // One attempt each, begun at the first clock's tick at 10.
  initial begin
    assert property (@(posedge c1) 1 |-> accept_on (at_tick) @(posedge c2) 0)
      note("|->", "p"); else note("|->", "f");
    assert property (@(posedge c1) 1 |=> accept_on (at_tick) @(posedge c2) 0)
      note("|=> too late", "p"); else note("|=> too late", "f");
    assert property (@(posedge c1) 1 |=> accept_on (after_tick) @(posedge c2) 0)
      note("|=>", "p"); else note("|=>", "f");
    assert property (@(posedge c1) 1 #=# reject_on (after_tick) @(posedge c2) 1)
      note("#=#", "p"); else note("#=#", "f");
    assert property (@(posedge c1) 1 |=> accept_on (between) @(posedge c2) 0)
      note("|=> between", "p"); else note("|=> between", "f");
    assert property (@(posedge c1) 1 |=> accept_on (between) 0)
      note("one clock", "p"); else note("one clock", "f");
  end

  initial begin
    assert property (
        @(posedge c1) sync_reject_on (late) accept_on (late_too) ##9 1)
      note("outer sync", "p"); else note("outer sync", "f");
    assert property (
        @(posedge c1) accept_on (late_too) sync_reject_on (late) ##9 1)
      note("outer async", "p"); else note("outer async", "f");
    assert property (
        @(posedge c1) sync_reject_on (late) accept_on (between) ##9 1)
      note("inner first", "p"); else note("inner first", "f");
    assert property (
        @(posedge c1) sync_reject_on (late) accept_on (late_too)
            @(posedge c2) ##9 1)
      note("outer sync of two", "p"); else note("outer sync of two", "f");
  end

  initial
    expect (@(posedge c1) sync_reject_on (late) accept_on (late_too) ##9 1)
      note("expect, outer sync", "p"); else note("expect, outer sync", "f");
  initial
    expect (@(posedge c1) 1 |=> accept_on (after_tick) @(posedge c2) 0)
      note("expect, |=>", "p"); else note("expect, |=>", "f");
  initial
    expect (@(posedge c1) 1 |=> accept_on (between) @(posedge c2) 0)
      note("expect, |=> between", "p"); else note("expect, |=> between", "f");

  final begin
    check("|->", "10p ");
    check("|=> too late", "30f ");
    check("|=>", "11p ");
    check("#=#", "11f ");
    check("|=> between", "20p ");
    check("one clock", "50f ");
    check("outer sync", "50f ");
    check("outer async", "50p ");
    check("inner first", "20p ");
    check("outer sync of two", "50f ");
    check("expect, outer sync", "50f ");
    check("expect, |=>", "11p ");
    check("expect, |=> between", "20p ");
    $display("All checks passed");
  end
endmodule
