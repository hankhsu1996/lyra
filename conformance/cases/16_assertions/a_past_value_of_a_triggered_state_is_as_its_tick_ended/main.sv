// The triggered state of an event at a past tick is the one it had in the
// Postponed region of that tick's time step, while a variable beside it is
// read as of the Preponed region (LRM 16.5.1). So an event triggered anywhere
// in the step counts, after the clock's own procedures and in the Reactive
// region as well, and one triggered in a step without a tick does not. Which
// event a variable or an index names is part of that state, so it too is as
// the step ended. The default sampled value is false, which is the answer
// before the first tick whatever an initializer triggered.
package Shared;
  event ev;
endpackage

interface Bus;
  event ev;
endinterface

module Child (input bit clk);
  event ev;
  int idx = 0;
  clocking cb @(posedge clk);
    input #1step idx;
  endclocking
endmodule

class Keeper;
  static event ev;
endclass

module Top;
  localparam int kTicks = 6;
  // Whether each tick's step triggers the events, and `a` as it began.
  localparam bit kTriggered[kTicks] = '{0, 1, 1, 0, 1, 0};
  localparam bit kHeld[kTicks] = '{1, 1, 0, 1, 1, 0};

  bit clk = 0;
  bit a = 0;
  int tick = -1;

  event before_tick, after_tick, reactive;
  event elements[3];
  event keyed[string];
  event named, on, off;
  int which = 0;
  Bus bus ();
  Child child (clk);

  event early;
  function automatic bit TriggerEarly();
    -> early;
    return 1;
  endfunction
  bit triggered_early = TriggerEarly();

  function automatic bit At(int k);
    return k >= 0 && k < kTicks && kTriggered[k];
  endfunction

  function automatic void Expect(string what, int k, bit seen, bit expected);
    if (seen !== expected) begin
      $fatal(1, "%s at tick %0d: %b, expected %b", what, k, seen, expected);
    end
  endfunction

  // Read at a tick, the states are those of the ticks before it.
  int ticks_read = 0;
  always @(posedge clk) begin
    ticks_read++;
    Expect("before", tick, $past(before_tick.triggered), At(tick - 1));
    Expect("after", tick, $past(after_tick.triggered), At(tick - 1));
    Expect("reactive", tick, $past(reactive.triggered), At(tick - 1));
    Expect("two back", tick, $past(after_tick.triggered, 2), At(tick - 2));
    Expect("gated", tick, $past(after_tick.triggered, 1, tick != 3),
           tick == 4 ? At(2) : At(tick - 1));
    Expect("element", tick, $past(elements[1].triggered), At(tick - 1));
    Expect("indexed", tick, $past(elements[which].triggered), At(tick - 1));
    // The input stays the 1 its block sampled, though `child.idx` is then 0.
    Expect("clocking input", tick, $past(elements[child.cb.idx].triggered),
           At(tick - 1));
    Expect("keyed", tick, $past(keyed["one"].triggered), At(tick - 1));
    Expect("named", tick, $past(named.triggered), At(tick - 1));
    Expect("package", tick, $past(Shared::ev.triggered), At(tick - 1));
    Expect("interface", tick, $past(bus.ev.triggered), At(tick - 1));
    Expect("child", tick, $past(child.ev.triggered), At(tick - 1));
    Expect("class", tick, $past(Keeper::ev.triggered), At(tick - 1));
    Expect("early", tick, $past(early.triggered), 0);
    // The past of a past, and of a change.
    Expect("nested", tick, $past($past(after_tick.triggered)), At(tick - 2));
    Expect("past rose", tick, $past($rose(after_tick.triggered)),
           At(tick - 1) && !At(tick - 2));
    // Each part of an operand is as of its own region.
    Expect("both", tick, $past(a & after_tick.triggered),
           tick > 0 && kHeld[tick - 1] && At(tick - 1));
  end

  // The action block runs in the Reactive region.
  int passes = 0;
  assert property (@(posedge clk) $past(after_tick.triggered) == At(tick - 1))
    passes++;
  assert property (@(posedge clk) 1)
    if (At(tick)) -> reactive;

  initial begin
    keyed["one"] = elements[2];
    for (int k = 0; k < kTicks; k++) begin
      #1 a = kHeld[k];
      tick = k;
      named = At(k) ? off : on;
      which = At(k) ? 0 : 1;
      child.idx = 1;
      #1;
      if (At(k)) -> before_tick;
      clk = 1;
      a = !a;
      #0;
      // The clock's procedures have run.
      if (At(k)) begin
        -> after_tick;
        -> elements[1];
        -> keyed["one"];
        -> Shared::ev;
        -> bus.ev;
        -> child.ev;
        -> Keeper::ev;
      end
      -> on;
      named = At(k) ? on : off;
      which = At(k) ? 1 : 0;
      child.idx = 0;
      // The sampled value of a state is its current value.
      Expect("sampled", k, $sampled(named.triggered), At(k));
      Expect("sampled element", k, $sampled(elements[which].triggered), At(k));

      // In a step without a tick, the tick before is the past one.
      #1 clk = 0;
      Expect("fell", k, $fell(after_tick.triggered, @(posedge clk)), At(k));
      Expect("stable", k, $stable(after_tick.triggered, @(posedge clk)),
             !At(k));
      -> after_tick;
      Expect("rose", k, $rose(after_tick.triggered, @(posedge clk)), !At(k));
      Expect("changed", k, $changed(after_tick.triggered, @(posedge clk)),
             !At(k));
      Expect("between", k, $past(after_tick.triggered, 1, 1, @(posedge clk)),
             At(k));
      -> elements[1];
      Expect("sampled clocking input", k,
             $sampled(elements[child.cb.idx].triggered), 1);
    end
    #1;
    if (ticks_read != kTicks) $fatal(1, "%0d ticks read", ticks_read);
    if (passes != kTicks) $fatal(1, "%0d passes", passes);
    if (!triggered_early) $fatal(1, "the initializer did not run");
    $display("All checks passed");
  end
endmodule
