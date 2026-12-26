// Two clocks that tick in one time step tick together whichever is heard first
// there (LRM 16.13.1, 16.13.2). Here the first is driven by a program, so it
// rises in the Reactive region, after the property was evaluated in the
// Observed region for the tick of the second (LRM 4.4.2), and what it hands
// over at that step still reads that tick.
program Driver (input bit at_step, input bit rises, output bit c);
  initial forever begin
    @(posedge at_step);
    c = rises;
    #1 c = 0;
  end
endprogram

module Top;
  localparam int LAST = 11;

  // Step k is at time 10k + 10, and what it reads is written five units before.
  localparam bit [0:LAST] C = 12'b1011_0101_1010;
  localparam bit [0:LAST] D = 12'b1101_1001_0110;
  localparam bit [0:LAST] A = 12'b1011_0111_1010;
  localparam bit [0:LAST] B = 12'b0101_1001_0100;
  localparam bit [0:LAST] G = 12'b0000_0001_0000;

  bit c, d, a, b, g, at_step, rises;
  int k;

  Driver driver (.*);

  // The step each attempt of a form was decided at, `p` where it held and `f`
  // where it failed. What the end of the run decides is left out.
  string seen[string];
  function automatic void note(string form, string verdict);
    if (k > LAST) return;
    if (!seen.exists(form)) seen[form] = "";
    seen[form] = {seen[form], $sformatf("%0d%s ", k, verdict)};
  endfunction

  function automatic void check(string form, string want);
    if (!seen.exists(form)) $fatal(1, "%s was never decided", form);
    if (seen[form] != want)
      $fatal(1, "%s was decided at %s, expected %s", form, seen[form], want);
  endfunction

  a_0: assert property (@(posedge c) a |-> @(posedge d) b)
      note("|->", "p"); else note("|->", "f");
  a_1: assert property (@(posedge c) a |=> @(posedge d) b)
      note("|=>", "p"); else note("|=>", "f");
  a_2: assert property (@(posedge c) a ##0 @(posedge d) b)
      note("##0", "p"); else note("##0", "f");
  a_3: assert property (@(posedge c) a ##1 @(posedge d) b)
      note("##1", "p"); else note("##1", "f");
  a_4: assert property (@(posedge c) a ##1 a |-> @(posedge d) b)
      note("after two", "p"); else note("after two", "f");
  a_5: assert property (@(posedge c) ##[0:2] a |-> @(posedge d) b)
      note("each match", "p"); else note("each match", "f");
  a_6: assert property (@(posedge c) a |-> @(posedge d) ##[1:2] b)
      note("longer", "p"); else note("longer", "f");
  a_7: assert property (@(posedge c) a |-> @(posedge d) b until !a)
      note("until", "p"); else note("until", "f");
  a_8: assert property (@(posedge c) a |-> @(posedge d) nexttime b)
      note("nexttime", "p"); else note("nexttime", "f");
  a_9: assert property (@(posedge c) a |-> @(posedge d) always [0:1] b)
      note("always", "p"); else note("always", "f");
  a_10: assert property (@(posedge c) a |-> @(posedge d) if (b) 1 else @(posedge c) a)
      note("if", "p"); else note("if", "f");
  a_11: assert property (@(posedge c) a |-> (@(posedge d) b |=> @(posedge c) a) and a)
      note("and back", "p"); else note("and back", "f");
  a_12: assert property (@(posedge c) a |-> not (@(posedge d) b))
      note("not", "p"); else note("not", "f");
  a_13: assert property (@(posedge c) a |-> @(posedge d) sync_reject_on (g) ##1 1)
      note("sync_reject_on", "p"); else note("sync_reject_on", "f");

  initial begin
    #5;
    for (int at = 0; at <= LAST; at++) begin
      k = at;
      a = A[at];
      b = B[at];
      g = G[at];
      rises = C[at];
      #5 d = D[at];
      at_step = 1;
      #1 d = 0;
      at_step = 0;
      #4;
    end
    k = LAST + 1;
    #1 $finish;
  end

  final begin
    check("|->", "0f 3p 3p 7p 7p 9p 10f ");
    check("|=>", "1p 3p 4p 7p 9p 9p ");
    check("##0", "0f 3p 3p 7p 7p 9p 10f ");
    check("##1", "1p 3p 4p 7p 9p 9p ");
    check("after two", "3p 3p 7p 7p 9p 10f ");
    check("each match", "0f 7p 7p 9p 10f 10f 10f ");
    check("longer", "1p 4p 4p 9p 9p ");
    check("until", "0f 4p 4p 9p 9p 9p 10f ");
    check("nexttime", "1p 4p 4p 9p 9p 10f ");
    check("always", "0f 4p 4p 9p 9p 10f 10f ");
    check("if", "0p 3p 3p 7p 7p 9p 10p ");
    check("and back", "0p 5p 5p 8p 8p 10p 10p ");
    check("not", "0p 3f 3f 7f 7f 9f 10p ");
    check("sync_reject_on", "1p 4p 4p 7f 7f 10p ");
    $display("All checks passed");
  end
endmodule
