// Every assertion under one clocking event is evaluated at each of its ticks
// (LRM 16.5), and what one of them concludes, waits for, is disabled by or is
// controlled to do says nothing of the ones beside it. Side by side under one
// `posedge clk` stand properties answered at the tick an attempt begins at,
// properties answered some ticks later, one keeping a local variable (LRM
// 16.10), one going on under another clock (LRM 16.13.2), each of the
// directives (LRM 16.14), one disabled at a tick and one between two (LRM
// 16.12), one turned off for a while and one killed with an attempt pending
// (LRM 20.11), and ones reading an earlier tick's values in the property and
// in the action block (LRM 16.9.3).
program Held (
    input logic clk, input logic a, input logic b,
    output int passes = 0, output int fails = 0);
  assert property (@(posedge clk) a |-> b) passes++; else fails++;
endprogram

module Top;
  logic clk = 0;
  logic a = 0;
  logic b = 0;
  logic rst = 0;
  logic glitch = 0;
  int v = -1;

  int now_p = 0, now_f = 0;
  int window_p = 0, window_f = 0;
  int local_p = 0, local_f = 0;
  int crossing_p = 0, crossing_f = 0;
  int assumed_p = 0, assumed_f = 0;
  int covered = 0;
  int off_p = 0, off_f = 0;
  int killed_p = 0, killed_f = 0;
  int disabled_p = 0, disabled_f = 0;
  int between_p = 0, between_f = 0;
  int past_p = 0, past_f = 0;
  int past_sum = 0;
  int each_p[2] = '{default: 0};
  int each_f[2] = '{default: 0};

  property later_by(int ticks_apart);
    int x;
    (a, x = v) |=> ##1 v == x + ticks_apart;
  endproperty

  assert property (@(posedge clk) a |-> b) now_p++; else now_f++;
  assert property (@(posedge clk) a |-> ##[1:3] b) window_p++; else window_f++;
  assert property (@(posedge clk) later_by(2)) local_p++; else local_f++;
  assert property (@(posedge clk) later_by(3)) local_p++; else local_f++;
  assert property (@(posedge clk) a |=> @(negedge clk) b) crossing_p++;
    else crossing_f++;
  assume property (@(posedge clk) a || b) assumed_p++; else assumed_f++;
  cover property (@(posedge clk) a ##1 !a) covered++;
  off: assert property (@(posedge clk) a |-> b) off_p++; else off_f++;
  killed: assert property (@(posedge clk) a |-> ##[1:3] b) killed_p++;
    else killed_f++;
  assert property (@(posedge clk) disable iff (rst) a |-> b) disabled_p++;
    else disabled_f++;
  assert property (@(posedge clk) disable iff (glitch) a |-> ##[1:3] b)
    between_p++; else between_f++;
  assert property (@(posedge clk) $rose(b) |-> $past(v) == v - 1) past_p++;
    else past_f++;
  assert property (@(posedge clk) a |-> b) else past_sum += $past(v);

  for (genvar i = 0; i < 2; i++) begin : each
    assert property (@(posedge clk) a |-> b == i) each_p[i]++;
      else each_f[i]++;
  end

  int held_p, held_f;
  Held held (clk, a, b, held_p, held_f);

  task automatic Expect(string what, int got, int want);
    if (got !== want) $fatal(1, "%s: %0d, expected %0d", what, got, want);
  endtask

  // The values at tick k are bit k of each, and `v` is k. The tick is at
  // 10k + 5 and the fall after it at 10k + 10.
  localparam bit [0:9] kA = 10'b1010001000;
  localparam bit [0:9] kB = 10'b1000100001;

  initial begin
    for (int k = 0; k < 10; k++) begin
      #2;
      v = k;
      a = kA[k];
      b = kB[k];
      rst = k == 2;
      if (k == 1) $assertoff(0, Top.off);
      if (k == 5) $asserton(0, Top.off);
      if (k == 7) $assertkill(0, Top.killed);
      #3 clk = 1;
      #2 glitch = k == 7;
      #1 glitch = 0;
      #2 clk = 0;
    end
    #1;

    // Of `a |-> b`, the attempts at ticks 2 and 6 fail.
    Expect("now_p", now_p, 8);
    Expect("now_f", now_f, 2);
    // The attempt at tick 0 sees no `b` by tick 3; those at 2 and 6 do, at 4
    // and at 9.
    Expect("window_p", window_p, 9);
    Expect("window_f", window_f, 1);
    // `v` is two greater two ticks later, and never three.
    Expect("local_p", local_p, 17);
    Expect("local_f", local_f, 3);
    Expect("crossing_p", crossing_p, 8);
    Expect("crossing_f", crossing_f, 2);
    Expect("assumed_p", assumed_p, 5);
    Expect("assumed_f", assumed_f, 5);
    Expect("covered", covered, 3);
    // No attempt begins from tick 1 to tick 4.
    Expect("off_p", off_p, 5);
    Expect("off_f", off_f, 1);
    // The attempt of tick 6 is aborted, and none begins after it.
    Expect("killed_p", killed_p, 5);
    Expect("killed_f", killed_f, 1);
    // The attempt at tick 2 is disabled.
    Expect("disabled_p", disabled_p, 8);
    Expect("disabled_f", disabled_f, 1);
    // The attempt of tick 6 is disabled after tick 7, where the one of tick 7
    // has ended.
    Expect("between_p", between_p, 8);
    Expect("between_f", between_f, 1);
    Expect("past_p", past_p, 10);
    Expect("past_f", past_f, 0);
    // The failures at ticks 2 and 6 read `v` as of ticks 1 and 5.
    Expect("past_sum", past_sum, 6);
    Expect("each_p[0]", each_p[0], 9);
    Expect("each_f[0]", each_f[0], 1);
    Expect("each_p[1]", each_p[1], 8);
    Expect("each_f[1]", each_f[1], 2);
    Expect("held_p", held_p, 8);
    Expect("held_f", held_f, 2);
    $display("All checks passed");
    $finish;
  end
endmodule
