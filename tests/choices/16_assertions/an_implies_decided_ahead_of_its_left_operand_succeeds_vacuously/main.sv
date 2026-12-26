// `p1 implies p2` is nonvacuous only where `p1` is true and both operands are
// nonvacuous (LRM 16.14.8), and a success is reported at the tick it is decided
// (LRM 16.14.3). Where `p2` holds before `p1` has an answer, the standard does
// not say whether `p1` is true for the report. Lyra takes it to be true once it
// has held and not before, so such a success is vacuous, whether the sequence
// still to match is weak or strong and whatever it comes to later.
//
// The left operands take two ticks. The attempt of tick 1 finds `d` at once and
// that of tick 3 finds it as its left operand matches, so only the latter
// succeeds nonvacuously. Tick k lands at 10k - 5, and every value is written at
// a multiple of 10, between ticks.
module Top;
  logic clk = 0;
  logic c = 0;
  logic d = 0;
  int weak_left = 0;
  int strong_left = 0;
  int fails = 0;

  always #5 clk = ~clk;

  assert property (@(posedge clk) weak(c ##1 c) implies ##[0:1] d)
    weak_left = weak_left + 1;
  else
    fails = fails + 1;
  assert property (@(posedge clk) strong(c ##1 c) implies ##[0:1] d)
    strong_left = strong_left + 1;
  else
    fails = fails + 1;

  task automatic Expect(input int want, input string step);
    if (weak_left !== want || strong_left !== want || fails !== 0) begin
      $fatal(1, "%s: %0d and %0d passes and %0d fails", step, weak_left,
             strong_left, fails);
    end
  endtask

  initial begin
    $assertvacuousoff;

    c = 1;
    d = 1;
    #10;
    Expect(0, "decided ahead of the left operand");

    c = 0;
    d = 0;
    #10;
    Expect(0, "the left operand failed");

    c = 1;
    #10;
    Expect(0, "neither operand answered");

    d = 1;
    #10;
    Expect(1, "both operands hold at one tick");
    $display("All checks passed");
    $finish;
  end
endmodule
