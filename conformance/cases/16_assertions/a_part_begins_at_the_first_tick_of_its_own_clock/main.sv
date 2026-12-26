// A part of a property written over a clock of its own reads nothing until that
// clock ticks, however far ahead of the tick it was come to: an `until`, a
// `nexttime`, a range or an `if` counts from that tick on, an abort of one
// clock reaches what waits for a tick of another, and a property that names
// itself changes clock each time round (LRM 16.12.12, 16.12.14, 16.12.17,
// 16.13.2, 16.13.3).
//
// What an attempt never came to ask leaves it vacuous (LRM 16.14.8), so the same
// forms are asked twice, once with the vacuous passes left out.
module Forms #(bit ASKED) (input bit c0, c1, c2, a, b, d, h, g, int k);
  // The step each attempt of a form was decided at, `p` where it held and `f`
  // where it failed. What the end of the run decides is left out.
  string seen[string];
  function automatic void note(string form, string verdict);
    if (k > 11) return;
    if (!seen.exists(form)) seen[form] = "";
    seen[form] = {seen[form], $sformatf("%0d%s ", k, verdict)};
  endfunction

  function automatic void check(string form, string every, string asked);
    automatic string want = ASKED ? asked : every;
    if (!seen.exists(form)) $fatal(1, "%s was never decided", form);
    if (seen[form] != want)
      $fatal(1, "%s (asked %0d) was decided at %s, expected %s", form, ASKED,
             seen[form], want);
  endfunction

  a_until: assert property (@(posedge c0) a |=> @(posedge c1) b until d)
      note("until", "p"); else note("until", "f");
  a_s_until: assert property (@(posedge c0) a |=> @(posedge c1) a s_until d)
      note("s_until", "p"); else note("s_until", "f");
  a_until_with: assert property (
      @(posedge c0) a |=> @(posedge c1) b until_with d)
      note("until_with", "p"); else note("until_with", "f");
  a_nexttime: assert property (@(posedge c0) a |=> @(posedge c1) nexttime b)
      note("nexttime", "p"); else note("nexttime", "f");
  a_s_nexttime: assert property (@(posedge c0) a |=> @(posedge c1) s_nexttime b)
      note("s_nexttime", "p"); else note("s_nexttime", "f");
  a_always: assert property (@(posedge c0) a |=> @(posedge c1) always [1:2] a)
      note("always", "p"); else note("always", "f");
  a_eventually: assert property (@(posedge c0) a |=> @(posedge c1) s_eventually d)
      note("s_eventually", "p"); else note("s_eventually", "f");
  a_strong: assert property (
      @(posedge c0) a |=> @(posedge c1) strong(a ##[1:2] d))
      note("strong", "p"); else note("strong", "f");
  a_if: assert property (
      @(posedge c0) a |=> @(posedge c1)
          if (a) @(posedge c2) b else @(posedge c0) a)
      note("if", "p"); else note("if", "f");

  a_both: assert property (
      @(posedge c0) a |=> (@(posedge c1) b) and (@(posedge c2) a))
      note("and", "p"); else note("and", "f");
  a_either: assert property (
      @(posedge c0) a |=> (@(posedge c1) b) or (@(posedge c2) b))
      note("or", "p"); else note("or", "f");
  a_not: assert property (@(posedge c0) a |=> not (@(posedge c1) b))
      note("not", "p"); else note("not", "f");
  a_iff: assert property (
      @(posedge c0) a |=> (@(posedge c1) b) iff (@(posedge c2) b))
      note("iff", "p"); else note("iff", "f");
  a_implies: assert property (
      @(posedge c0) a |=> (@(posedge c2) a) implies (@(posedge c1) a |=> b))
      note("implies", "p"); else note("implies", "f");
  // The left side is of another clock than the `until`.
  a_under_until: assert property (
      @(posedge c0) a |=> (@(posedge c1) b) until d)
      note("under until", "p"); else note("under until", "f");

  // `h` is true between two steps alone, and `g` from there past the next.
  a_reject: assert property (
      @(posedge c0) a |=> reject_on (h) (@(posedge c1) a ##1 a))
      note("reject_on", "p"); else note("reject_on", "f");
  a_accept: assert property (
      @(posedge c0) a |=> @(posedge c1) accept_on (h) d)
      note("accept_on", "p"); else note("accept_on", "f");
  a_sync_reject: assert property (
      @(posedge c0) a |=> sync_reject_on (g) (@(posedge c1) a ##1 a))
      note("sync_reject_on", "p"); else note("sync_reject_on", "f");
  a_sync_accept: assert property (
      @(posedge c0) a |=> @(posedge c1) sync_accept_on (g) (@(posedge c2) d))
      note("sync_accept_on", "p"); else note("sync_accept_on", "f");

  property turns;
    (@(posedge c1) a) and (@(posedge c0) b |=> turns);
  endproperty
  a_turns: assert property (@(posedge c0) a |=> turns)
      note("recursion", "p"); else note("recursion", "f");

  function automatic void check_all();
    check("until", "1p 4p 7f 9p 10p ", "1p 4p 7f 10p ");
    check("s_until", "1p 4p 9p 10p 10p ", "1p 4p 10p 10p ");
    check("until_with", "1p 4f 7f 9p 10f ", "1p 4f 7f 10f ");
    check("nexttime", "2f 7f 9p 10f ", "2f 7f 10f ");
    check("s_nexttime", "2f 7f 9p 10f ", "2f 7f 10f ");
    check("always", "4p 9p 10p ", "4p 10p ");
    check("s_eventually", "1p 4p 9p 10p 10p ", "1p 4p 10p 10p ");
    check("strong", "1f 9p 10p 10p ", "1f 10p 10p ");
    check("if", "2p 5p 7f 9p ", "2p 5p 7f ");
    check("and", "3p 4f 7f 9p 10f ", "3p 4f 7f 10f ");
    check("or", "1p 3p 7f 8p 9p ", "1p 3p 7f 8p ");
    check("not", "1f 4p 7p 9p 10p ", "1f 4p 7p 10p ");
    check("iff", "3p 4f 7p 9p 10f ", "3p 4f 7p 10f ");
    check("implies", "1p 7f 9p 10f ", "7f 10f ");
    check("under until", "2f 7f 7f 9p 9p ", "2f 7f 7f 9p ");
    check("reject_on", "1f 3f 8f 8f 9p ", "1f 3f 8f 8f ");
    check("accept_on", "1p 3p 7f 8p 9p ", "1p 7f ");
    check("sync_reject_on", "1f 7f 7f 9p ", "1f 7f 7f ");
    check("sync_accept_on", "3f 3f 7p 8f 9p ", "3f 3f 8f ");
    check("recursion", "1f 7p 7p 9p ", "1f 7p 7p ");
  endfunction
endmodule

module Top;
  localparam int LAST = 11;

  // Step k is at time 10k + 10, and what it reads is written five units before.
  // All three clocks tick together at step 7, the first two at 2 and the first
  // and the third at 0 and 5.
  localparam bit [0:LAST] C0 = 12'b1010_0101_0100;
  localparam bit [0:LAST] C1 = 12'b0110_1001_0010;
  localparam bit [0:LAST] C2 = 12'b1001_0101_1000;
  localparam bit [0:LAST] A  = 12'b1011_1101_1011;
  localparam bit [0:LAST] B  = 12'b1101_0110_1101;
  localparam bit [0:LAST] D  = 12'b0100_1010_0110;
  localparam bit [0:LAST] H  = 12'b0001_0000_1000;
  localparam bit [0:LAST] G  = 12'b0000_0010_0000;

  bit c0, c1, c2, a, b, d, h, g;
  int k;

  Forms #(.ASKED(0)) every (.*);
  Forms #(.ASKED(1)) asked (.*);

  initial begin
    $assertvacuousoff(0, asked);
    #5;
    for (int at = 0; at <= LAST; at++) begin
      k = at;
      a = A[at];
      b = B[at];
      d = D[at];
      #5;
      c0 = C0[at];
      c1 = C1[at];
      c2 = C2[at];
      #1;
      if (at != 0 && G[at-1]) g = 0;
      h = H[at];
      if (G[at]) g = 1;
      #1;
      c0 = 0;
      c1 = 0;
      c2 = 0;
      #1 h = 0;
      #2;
    end
    k = LAST + 1;
    #1 $finish;
  end

  final begin
    every.check_all();
    asked.check_all();
    $display("All checks passed");
  end
endmodule
