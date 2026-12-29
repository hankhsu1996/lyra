// The past value of an expression holding a function call is what the call
// answered in the earlier time step (LRM 16.5.1, 16.9.3), whichever way the
// function is declared: in a module, in a package, as a static method of a
// class, or in an interface instance. Each function here reads a variable no
// argument names, which changes between two ticks, so an answer worked out
// where the past value is read differs from the one of the earlier step.
//
// A value change function compares with that same earlier step. An argument may
// be a past value, a default the declaration gives, or the triggered state of
// an event, which is as the earlier step ended (LRM 16.5.1). A call within a
// `with` clause or under a pattern is part of the expression as any other is.
package Shared;
  int level = 0;
  function automatic int get(int plus = 0);
    return level + plus;
  endfunction
endpackage

class Keeper;
  static int level = 0;
  static function int get();
    return level;
  endfunction
endclass

interface Bus;
  int level = 0;
  function automatic int get();
    return level;
  endfunction
endinterface

module Top;
  typedef union tagged {
    void Empty;
    int Held;
  } slot_t;

  localparam int kTicks = 6;
  // What every function answers at each tick.
  localparam int kLevel[kTicks] = '{0, 1, 1, 0, 1, 2};

  bit clk = 0;
  int tick = -1;
  int level = 0;
  int one = 1;
  int q[$] = '{1, 2};
  slot_t slot = tagged Held 3;
  event ev;
  event evs[2];
  Bus bus ();
  virtual Bus held;
  int checks = 0;

  default clocking ticks @(posedge clk);
  endclocking

  function automatic int get();
    return level;
  endfunction
  function automatic int plus(int v);
    return v + level;
  endfunction
  function automatic int both(int v, bit triggered);
    return triggered ? v + 100 * level : -1;
  endfunction

  // What the variable was at the tick before the one the call is made in.
  function automatic int earlier();
    return $past(level);
  endfunction
  function automatic int Through();
    return held.get();
  endfunction

  function automatic int At(int k);
    return k >= 0 ? kLevel[k] : 0;
  endfunction

  task automatic Expect(string what, int seen, int expected);
    checks++;
    if (seen !== expected)
      $fatal(1, "%s at tick %0d: %0d, expected %0d", what, tick, seen,
             expected);
  endtask

  always @(posedge clk) begin
    automatic int now = At(tick);
    automatic int last = At(tick - 1);
    automatic int older = At(tick - 2);
    Expect("module", $past(get()), last);
    Expect("package", $past(Shared::get()), last);
    Expect("package argument", $past(Shared::get(one)), last + 1);
    Expect("static method", $past(Keeper::get()), last);
    Expect("interface", $past(bus.get()), last);
    if (tick >= 2) Expect("two back", $past(get(), 2), older);
    Expect("past inside the function", $past(earlier()), older);
    // The handle names no instance until the first tick is about to happen.
    if (tick >= 1) Expect("virtual interface", $past(Through()), last);
    Expect("nested call", $past(plus(plus(one))), 1 + 2 * last);
    Expect("operation", $past(get() * 10 + one), last * 10 + 1);

    Expect("rose", $rose(get()), now[0] && !last[0]);
    Expect("fell", $fell(Shared::get()), !now[0] && last[0]);
    Expect("stable", $stable(Keeper::get()), now == last);
    Expect("changed", $changed(bus.get()), now != last);

    Expect("past of past", $past($past(get())), older);
    Expect("call over past", $past(plus($past(get()))), older + last);
    Expect("past of rose", $past($rose(get())), last[0] && !older[0]);

    Expect("with", $past(q.sum() with (plus(item))), 3 + 2 * last);
    Expect("pattern",
           $past(slot matches tagged Held .n ? plus(n) : -1), 3 + last);

    // The tick 2 and the tick 4 are the ones whose steps trigger `ev`.
    Expect("triggered", $past(both(one, ev.triggered)),
           tick == 3 || tick == 5 ? 1 + 100 * last : -1);
    Expect("event a call chooses", $past(evs[plus(1) - level].triggered),
           tick == 3 || tick == 5);
  end

  initial begin
    for (int k = 0; k < kTicks; k++) begin
      #1 tick = k;
      held = bus;
      level = kLevel[k];
      Shared::level = kLevel[k];
      Keeper::level = kLevel[k];
      bus.level = kLevel[k];
      #1 clk = 1;
      #0;
      if (k == 2 || k == 4) begin
        ->ev;
        ->evs[1];
      end
      #1 clk = 0;
    end
    #1;
    if (checks != kTicks * 21 - 3)
      $fatal(1, "%0d checks ran, expected %0d", checks, kTicks * 21 - 3);
    $display("All checks passed");
  end
endmodule
