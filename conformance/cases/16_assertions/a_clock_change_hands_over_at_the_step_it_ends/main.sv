// Where the clock changes inside a property, what follows the change begins at
// the time step what precedes it ended, or at the next one, and is then read at
// the first tick of its own clock from there. `##0`, `|->`, `#-#`, `if` and
// `case` hand over at the same step, so a tick of the second clock in that very
// step counts; `##1`, `|=>` and `#=#` hand over at the next, so it does not (LRM
// 16.13.1, 16.13.2).
//
// Which of two clocks ticking in one time step rises first in the source
// decides nothing, since a property reads values sampled before either did (LRM
// 16.5.1).
module Top;
  localparam int LAST = 7;

  // Step k is at time 10k + 10, and what it reads is written five units before.
  // The two clocks tick together at steps 0 and 4. An attempt begins at each
  // tick of the first; at step 6 the second has no tick left.
  localparam bit [0:LAST] C1 = 8'b1010_1010;
  localparam bit [0:LAST] C2 = 8'b1101_1100;
  localparam bit [0:LAST] B  = 8'b1001_0100;
  localparam bit [0:LAST] D  = 8'b0000_1000;
  localparam bit [0:LAST] S  = 8'b1000_1000;

  bit c1, c2, b, d, s;
  int k;

  initial begin
    #5;
    for (int at = 0; at <= LAST; at++) begin
      k = at;
      b = B[at];
      d = D[at];
      s = S[at];
      #5;
      if (at == 4) begin
        c2 = C2[at];
        c1 = C1[at];
      end else begin
        c1 = C1[at];
        c2 = C2[at];
      end
      #1 c1 = 0;
      c2 = 0;
      #4;
    end
    $finish;
  end

  // The step each attempt of a form was decided at, `p` where it held and `f`
  // where it failed.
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

  a_same: assert property (@(posedge c1) 1 ##0 @(posedge c2) b)
      note("##0", "p"); else note("##0", "f");
  a_next: assert property (@(posedge c1) 1 ##1 @(posedge c2) b)
      note("##1", "p"); else note("##1", "f");
  a_overlap: assert property (@(posedge c1) 1 |-> @(posedge c2) b)
      note("|->", "p"); else note("|->", "f");
  a_nonoverlap: assert property (@(posedge c1) 1 |=> @(posedge c2) b)
      note("|=>", "p"); else note("|=>", "f");
  a_followed: assert property (@(posedge c1) 1 #-# @(posedge c2) b)
      note("#-#", "p"); else note("#-#", "f");
  a_followed_next: assert property (@(posedge c1) 1 #=# @(posedge c2) b)
      note("#=#", "p"); else note("#=#", "f");
  a_if: assert property (
      @(posedge c1) if (s) @(posedge c2) b else @(posedge c2) !b)
      note("if", "p"); else note("if", "f");
  a_case: assert property (
      @(posedge c1) case (s) 1'b1: @(posedge c2) b; default: @(posedge c2) !b;
      endcase)
      note("case", "p"); else note("case", "f");

  // The clock changes twice, and each change is a hand-over of its own.
  a_back: assert property (
      @(posedge c1) 1 ##1 @(posedge c2) b ##1 @(posedge c1) d)
      note("back", "p"); else note("back", "f");
  // A delay in the second clock counts its ticks alone.
  a_window: assert property (@(posedge c1) 1 |-> @(posedge c2) ##[1:2] b)
      note("window", "p"); else note("window", "f");
  a_strong: assert property (@(posedge c1) 1 |-> @(posedge c2) strong(b))
      note("strong", "p"); else note("strong", "f");

  final begin
    // From steps 0, 2 and 4 the second clock first ticks at 0, 3 and 4, where
    // `b` is 1, 1 and 0. From step 6 it never does, which leaves a weak
    // sequence holding when the run ends at step 7, and a strong one failing
    // (LRM 16.12.2).
    check("##0", "0p 3p 4f 7p ");
    check("|->", "0p 3p 4f 7p ");
    check("#-#", "0p 3p 4f 7p ");
    check("strong", "0p 3p 4f 7f ");
    // From the step after each, it first ticks at 1, 3 and 5.
    check("##1", "1f 3p 5p 7p ");
    check("|=>", "1f 3p 5p 7p ");
    check("#=#", "1f 3p 5p 7p ");
    // `s` is 1, 0 and 1 at steps 0, 2 and 4.
    check("if", "0p 3f 4f 7p ");
    check("case", "0p 3f 4f 7p ");
    // `b` fails at 1; it holds at 3 and at 5, and the first clock then ticks at
    // 4, where `d` holds, and at 6, where it does not.
    check("back", "1f 4p 6f 7p ");
    // From 0 the window is the ticks at 1 and 3; from 2 it opens at the tick at
    // 3 and is those at 4 and 5; from 4, the one at 5 is its first.
    check("window", "3p 5p 5p 7p ");
    $display("All checks passed");
  end
endmodule
