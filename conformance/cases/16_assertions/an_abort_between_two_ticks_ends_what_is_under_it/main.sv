// An asynchronous abort is over at the first time step its condition's sampled
// value is true at, whether or not the clock ticks there (LRM 16.12.14). What
// is waiting under it is settled in that step, in every attempt at once, and
// what the property around it comes to by that is told there too, where nothing
// else it waits for is left.
module Top;
  bit clk;
  // The clock ticks at 5, 15 and so on to 195, an attempt beginning at each.
  initial repeat (40) #5 clk = !clk;

  // `hit` is sampled true at 44 alone, `long_hit` from 65 to 84, its ticks
  // at 65 and 75, and `glitch` never, since no step begins with it true.
  // `values` is 1 for the attempts begun by 35.
  bit hit, long_hit, glitch;
  int values = 1;
  initial begin
    #42 hit = 1;
    #2 hit = 0;
    glitch = 1;
    glitch = 0;
    #18 long_hit = 1;
    #22 long_hit = 0;
  end
  always @(posedge clk) if ($time == 35) values <= 2;

  typedef struct {
    int between_pass, between_fail, pass, fail;
  } told_t;
  told_t told[string];

  function automatic void holds(string form);
    if ($time == 44) told[form].between_pass++;
    told[form].pass++;
  endfunction
  function automatic void fails(string form);
    if ($time == 44) told[form].between_fail++;
    told[form].fail++;
  endfunction

  default clocking @(posedge clk); endclocking

  sequence nine; ##9 1; endsequence

  assert property (accept_on (hit) nine) holds("accept"); else fails("accept");
  assert property (reject_on (hit) nine) holds("reject"); else fails("reject");
  assert property (accept_on (hit) ##1 1)
    holds("one left"); else fails("one left");
  assert property (accept_on (glitch) ##9 0)
    holds("glitch"); else fails("glitch");
  assert property (reject_on (long_hit) nine)
    holds("held"); else fails("held");

  assert property (not accept_on (hit) nine) holds("not"); else fails("not");
  assert property ((reject_on (hit) nine) or ##2 1)
    holds("or"); else fails("or");
  assert property ((reject_on (hit) nine) or (reject_on (hit) ##8 1))
    holds("or both"); else fails("or both");
  assert property ((accept_on (hit) nine) and nine)
    holds("and"); else fails("and");
  assert property ((reject_on (hit) nine) and nine)
    holds("and reject"); else fails("and reject");
  assert property ((reject_on (hit) nine) implies ##9 0)
    holds("implies"); else fails("implies");
  assert property ((accept_on (hit) nine) iff (reject_on (hit) nine))
    holds("iff"); else fails("iff");
  assert property (
      if (values == 1) accept_on (hit) nine else reject_on (hit) nine)
    holds("if"); else fails("if");

  assert property (1 |-> reject_on (hit) nine)
    holds("|->"); else fails("|->");
  assert property (1 |=> reject_on (hit) nine)
    holds("|=>"); else fails("|=>");
  assert property (1[*1:2] |-> accept_on (hit) nine)
    holds("two matches"); else fails("two matches");
  assert property (nexttime accept_on (hit) nine)
    holds("nexttime"); else fails("nexttime");
  assert property (always reject_on (hit) ##3 1)
    holds("always"); else fails("always");
  assert property (always accept_on (hit) ##3 1)
    holds("always accept"); else fails("always accept");
  assert property (s_eventually accept_on (hit) strong(##3 0))
    holds("s_eventually"); else fails("s_eventually");
  assert property ((reject_on (hit) nine) until 1'b0)
    holds("until"); else fails("until");

  assert property (accept_on (hit) reject_on (hit) nine)
    holds("outer accept"); else fails("outer accept");
  assert property (reject_on (hit) accept_on (hit) nine)
    holds("outer reject"); else fails("outer reject");
  assert property (reject_on (hit) always accept_on (hit) nine)
    holds("outer of two"); else fails("outer of two");
  assert property (sync_accept_on (hit) reject_on (hit) nine)
    holds("outer sync"); else fails("outer sync");

  property carried;
    int x;
    (1, x = values) |-> accept_on (hit) ##9 (x == 2);
  endproperty
  assert property (carried) holds("value"); else fails("value");

  // Every attempt is told one verdict, the ones that wait as the run ends by
  // what they wait for.
  function automatic void check(
      string form, int between_pass, int between_fail, int fail);
    told_t is = told[form];
    if (is.between_pass != between_pass || is.between_fail != between_fail)
      $fatal(1, "%s: %0d passed and %0d failed at 44, expected %0d and %0d",
             form, is.between_pass, is.between_fail, between_pass,
             between_fail);
    if (is.fail != fail || is.pass != 20 - fail)
      $fatal(1, "%s: %0d passed and %0d failed, expected %0d and %0d", form,
             is.pass, is.fail, 20 - fail, fail);
  endfunction

  initial begin
    #203;
    $finish;
  end

  final begin
    check("accept", 4, 0, 0);
    check("reject", 0, 4, 4);
    check("one left", 1, 0, 0);
    // Those begun by 105 come to the tick nine later.
    check("glitch", 0, 0, 11);
    // Those begun by 55 at 65, and those begun at 65 and 75 as they begin.
    check("held", 0, 0, 8);
    check("not", 0, 4, 20);
    check("or", 0, 0, 0);
    check("or both", 0, 4, 4);
    check("and", 0, 0, 0);
    check("and reject", 0, 4, 4);
    check("implies", 4, 0, 7);
    check("iff", 0, 4, 4);
    check("if", 4, 0, 0);
    check("|->", 0, 4, 4);
    // What the attempt begun at 35 asks begins at 45.
    check("|=>", 0, 3, 3);
    // The one begun at 35 still waits for the match that ends at 45.
    check("two matches", 3, 0, 0);
    check("nexttime", 3, 0, 0);
    check("always", 0, 4, 4);
    check("always accept", 0, 0, 0);
    // No evaluation begun after 35 holds.
    check("s_eventually", 4, 0, 16);
    check("until", 0, 4, 4);
    check("outer accept", 4, 0, 0);
    check("outer reject", 0, 4, 4);
    check("outer of two", 0, 4, 4);
    check("outer sync", 0, 4, 4);
    check("value", 4, 0, 0);
    $display("All checks passed");
  end
endmodule
