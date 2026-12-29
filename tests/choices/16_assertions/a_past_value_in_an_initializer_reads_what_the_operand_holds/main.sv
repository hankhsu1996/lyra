// A sampled value function in the initializer of a static variable, or in what
// the initializer calls, answers the default sampled value of its operand,
// since no clock has ticked (LRM 16.9.3). For a static variable that is "the
// value assigned in its declaration" (LRM 16.5.1), and no clause orders that
// assignment against the initializer reading it (LRM 6.8, 10.5). Lyra answers
// what the operand holds there, as a plain read of it does. Its initializers
// run in the order they are written, so an operand declared earlier answers the
// value its declaration assigned, and the value change functions compare that
// value with itself. This case holds Lyra to that.
package defaults;
  bit clk;
  int y = 3;
  int past = $past(y, 1, , @(posedge clk));
  bit rose = $rose(y, @(posedge clk));
  bit fell = $fell(y, @(posedge clk));
  bit stable = $stable(y, @(posedge clk));
  bit changed = $changed(y, @(posedge clk));
  int in_queue[$] = '{1, $past(y, 2, , @(posedge clk))};

  class Holder;
    static int z = 4;
    static int past = $past(z, 1, , @(posedge clk));
    static bit rose = $rose(z, @(posedge clk));
    static bit fell = $fell(z, @(posedge clk));
    static bit stable = $stable(z, @(posedge clk));
    static bit changed = $changed(z, @(posedge clk));
  endclass
endpackage

interface Bus;
  int held = 8;
  wire [3:0] undriven;
endinterface

module Top;
  bit clk;
  int y = 5;
  logic [3:0] unset;
  int row[4] = '{10, 11, 12, 13};
  event e;
  default clocking @(posedge clk);
  endclocking

  int past = $past(y);
  bit rose = $rose(y);
  bit fell = $fell(y);
  bit stable = $stable(y);
  bit changed = $changed(y);
  logic [3:0] past_unset = $past(unset);
  bit stable_unset = $stable(unset);
  int past_element = $past(row[2]);
  int past_of_past = $past($past(y) + 1, 2);
  bit past_triggered = $past(e.triggered);

  class Holder;
    static int z = 6;
    static int past = $past(z, 1, , @(posedge clk));
    int as_declared = $past(y);
    int as_constructed;
    function new();
      as_constructed = $past(y);
    endfunction
  endclass

  function automatic int twice(int value);
    return 2 * value;
  endfunction

  function automatic int past_y();
    return $past(y);
  endfunction

  function automatic int past_call();
    return $past(twice(y));
  endfunction

  function automatic bit y_changed();
    return $changed(y);
  endfunction

  Bus bus ();
  virtual Bus through = bus;

  function automatic int past_held();
    return $past(through.held);
  endfunction

  function automatic logic [3:0] past_undriven();
    return $past(through.undriven);
  endfunction

  // Of a net the default is its type's, x, whatever it holds (LRM 16.5.1).
  logic [3:0] net_by_function = past_undriven();
  bit held_changed = $changed(through.held);

  int by_function = past_y();
  int by_call = past_call();
  bit changed_by_function = y_changed();
  Holder early = new;

  initial begin
    static int in_a_block = $past(y, 1, , @(posedge clk));
    if (defaults::past !== 3 || defaults::rose !== 0 || defaults::fell !== 0 ||
        defaults::stable !== 1 || defaults::changed !== 0)
      $fatal(1, "package: %0d %b %b %b %b", defaults::past, defaults::rose,
             defaults::fell, defaults::stable, defaults::changed);
    if (defaults::in_queue.size() !== 2 || defaults::in_queue[1] !== 3)
      $fatal(1, "a queue's initializer: %p", defaults::in_queue);
    if (defaults::Holder::past !== 4 || defaults::Holder::rose !== 0 ||
        defaults::Holder::fell !== 0 || defaults::Holder::stable !== 1 ||
        defaults::Holder::changed !== 0)
      $fatal(1, "static property: %0d", defaults::Holder::past);
    if (past !== 5 || rose !== 0 || fell !== 0 || stable !== 1 || changed !== 0)
      $fatal(1, "module: %0d %b %b %b %b", past, rose, fell, stable, changed);
    if (past_unset !== 4'bxxxx || stable_unset !== 1)
      $fatal(1, "a variable never assigned: %b %b", past_unset, stable_unset);
    if (past_element !== 12) $fatal(1, "an element: %0d", past_element);
    if (past_of_past !== 6) $fatal(1, "nested: %0d", past_of_past);
    if (past_triggered !== 0) $fatal(1, "an event's state");
    if (Holder::past !== 6) $fatal(1, "a module's class: %0d", Holder::past);
    if (net_by_function !== 4'bxxxx)
      $fatal(1, "a net of an instance: %b", net_by_function);
    if (held_changed !== 0) $fatal(1, "an instance's variable changed");
    if (by_function !== 5) $fatal(1, "a function: %0d", by_function);
    if (by_call !== 10) $fatal(1, "a call in the operand: %0d", by_call);
    if (changed_by_function !== 0) $fatal(1, "a change asked by a function");
    if (early.as_declared !== 5 || early.as_constructed !== 5)
      $fatal(1, "a constructor: %0d %0d", early.as_declared,
             early.as_constructed);
    if (in_a_block !== 5) $fatal(1, "a static local: %0d", in_a_block);

    // The same functions answer from the ticks once some have come, and the
    // default before that is still the value the declaration assigned.
    y = 20;
    #1;
    if (past_y() !== 5) $fatal(1, "before a tick: %0d", past_y());
    if (past_held() !== 8) $fatal(1, "an instance's: %0d", past_held());
    clk = 1;
    #1 clk = 0;
    y = 30;
    #1;
    if (past_y() !== 20 || past_call() !== 40)
      $fatal(1, "after a tick: %0d %0d", past_y(), past_call());
    if (by_function !== 5) $fatal(1, "an initializer ran again");
    $display("All checks passed");
  end
endmodule
