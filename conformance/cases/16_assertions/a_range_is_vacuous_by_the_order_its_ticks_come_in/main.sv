// Whether a range of ticks succeeds vacuously is told by the order of the ticks
// its operand is evaluated at, not of when each evaluation has its answer (LRM
// 16.14.8 r and t). `s_eventually [m:n] p` is nonvacuous only where some
// evaluation of `p` is, with `p` holding at no tick before it in the range, and
// `s_always [m:n] p` where some evaluation is, with `p` failing at none before
// it. `$assertvacuousoff` keeps a vacuous success from running the pass
// statement (LRM 20.11), so each count is of nonvacuous successes.
//
// Every property is asked for from the first tick alone, by an assertion an
// `initial` procedure reaches once and by one of the module whose attempts at
// the later ticks are vacuous, and evaluates its operand at the first two
// ticks. Bit k of a trace is its value at tick k, counted from 0. The operand
// holds vacuously where neither `slow ##2 done` nor `fast` matches, which is
// known two ticks on where `slow` holds, and where `fast` holds it is
// nonvacuous at once and waits for `never`, which never comes.
//
// Ticks land at 10k + 5, and every value is written at a multiple of 10.
module Top;
  logic clk = 0;
  int tick = 0;
  logic never = 0;

  logic [7:0] at_first = 8'b0000_0001;
  logic [7:0] at_second = 8'b0000_0010;
  logic [7:0] at_third = 8'b0000_0100;

  int reached[5] = '{default: 0};
  int declared[5] = '{default: 0};
  int fails = 0;

  always #5 clk = ~clk;
  always @(negedge clk) tick = tick + 1;

  // The evaluation at tick 0 holds vacuously at tick 2, when the one at tick 1
  // has been nonvacuous for a tick and does not hold.
  property VacuousFirst;
    s_eventually [0:1]
        (((at_first[tick] ##2 never) or at_second[tick])
            |-> strong(##[1:9] never));
  endproperty

  // The evaluation at tick 1 holds vacuously at tick 3, and the one at tick 0
  // is nonvacuous and has not held.
  property NonvacuousFirst;
    s_eventually [0:1]
        (((at_second[tick] ##2 never) or at_first[tick])
            |-> strong(##[1:9] never));
  endproperty

  // No evaluation is ever nonvacuous.
  property EveryVacuous;
    s_eventually [0:1]
        ((at_first[tick] ##2 never) |-> strong(##[1:9] never));
  endproperty

  // None fails, so one nonvacuous evaluation is enough wherever it comes.
  property AlwaysNonvacuousSecond;
    s_always [0:1] (at_second[tick] |-> ##1 at_third[tick]);
  endproperty

  property AlwaysVacuous;
    s_always [0:1] ((at_first[tick] ##2 never) |-> ##1 never);
  endproperty

  initial
    assert property (@(posedge clk) VacuousFirst) reached[0]++; else fails++;
  initial
    assert property (@(posedge clk) NonvacuousFirst) reached[1]++;
    else fails++;
  initial
    assert property (@(posedge clk) EveryVacuous) reached[2]++; else fails++;
  initial
    assert property (@(posedge clk) AlwaysNonvacuousSecond) reached[3]++;
    else fails++;
  initial
    assert property (@(posedge clk) AlwaysVacuous) reached[4]++; else fails++;

  assert property (@(posedge clk) tick == 0 |-> VacuousFirst) declared[0]++;
  else fails++;
  assert property (@(posedge clk) tick == 0 |-> NonvacuousFirst) declared[1]++;
  else fails++;
  assert property (@(posedge clk) tick == 0 |-> EveryVacuous) declared[2]++;
  else fails++;
  assert property (@(posedge clk) tick == 0 |-> AlwaysNonvacuousSecond)
    declared[3]++;
  else fails++;
  assert property (@(posedge clk) tick == 0 |-> AlwaysVacuous) declared[4]++;
  else fails++;

  initial begin
    static int expected[5] = '{0, 1, 0, 1, 0};
    $assertvacuousoff;
    #80;
    foreach (expected[i]) begin
      if (reached[i] !== expected[i]) begin
        $fatal(1, "property %0d reached once: %0d", i, reached[i]);
      end
      if (declared[i] !== expected[i]) begin
        $fatal(1, "property %0d of the module: %0d", i, declared[i]);
      end
    end
    if (fails !== 0) $fatal(1, "%0d fails", fails);
    $display("All checks passed");
    $finish;
  end
endmodule
