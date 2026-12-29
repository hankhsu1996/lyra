// "$past can be used in any SystemVerilog expression" (LRM 16.9.3), so the
// initializer of a static variable can hold one, and so can what runs while an
// initializer is evaluated: a function it calls and the constructor of an
// object it makes. No tick of any clock has come there, so $past answers the
// default sampled value of its operand, which for a static variable declared
// with no initializer is its type's default, x for logic (LRM 16.5.1, 6.8). The
// value change functions compare that default with itself: $stable is true, and
// $rose, $fell and $changed are false.
package defaults;
  bit clk;
  logic [3:0] y;
  logic [3:0] past = $past(y, 1, , @(posedge clk));
  logic rose = $rose(y, @(posedge clk));
  logic fell = $fell(y, @(posedge clk));
  logic stable = $stable(y, @(posedge clk));
  logic changed = $changed(y, @(posedge clk));
  logic [3:0] in_queue[$] = '{1, $past(y, 2, , @(posedge clk))};

  class Holder;
    static logic [3:0] z;
    static logic [3:0] past = $past(z, 1, , @(posedge clk));
    static logic rose = $rose(z, @(posedge clk));
    static logic fell = $fell(z, @(posedge clk));
    static logic stable = $stable(z, @(posedge clk));
    static logic changed = $changed(z, @(posedge clk));
  endclass
endpackage

module Top;
  bit clk;
  logic [3:0] y;
  logic [3:0] row[4];
  wire [3:0] undriven;
  event e;
  default clocking @(posedge clk);
  endclocking

  logic [3:0] past = $past(y);
  logic rose = $rose(y);
  logic fell = $fell(y);
  logic stable = $stable(y);
  logic changed = $changed(y);
  logic [3:0] past_element = $past(row[2]);
  logic [3:0] past_of_past = $past($past(y), 2);
  logic [3:0] past_net = $past(undriven);
  bit past_triggered = $past(e.triggered);

  class Holder;
    static logic [3:0] z;
    static logic [3:0] past = $past(z, 1, , @(posedge clk));
    logic [3:0] as_declared = $past(y);
    logic [3:0] as_constructed = 1;
    function new();
      as_constructed = $past(y);
    endfunction
  endclass

  function automatic logic [3:0] inverted(logic [3:0] value);
    return ~value;
  endfunction

  function automatic logic [3:0] past_y();
    return $past(y);
  endfunction

  function automatic logic [3:0] past_call();
    return $past(inverted(y));
  endfunction

  function automatic logic y_changed();
    return $changed(y);
  endfunction

  logic [3:0] by_function = past_y();
  logic [3:0] by_call = past_call();
  logic changed_by_function = y_changed();
  Holder early = new;

  initial begin
    static logic [3:0] in_a_block = $past(y, 1, , @(posedge clk));
    if (defaults::past !== 4'bxxxx || defaults::rose !== 0 ||
        defaults::fell !== 0 || defaults::stable !== 1 ||
        defaults::changed !== 0)
      $fatal(1, "package: %b %b %b %b %b", defaults::past, defaults::rose,
             defaults::fell, defaults::stable, defaults::changed);
    if (defaults::in_queue.size() !== 2 || defaults::in_queue[1] !== 4'bxxxx)
      $fatal(1, "a queue's initializer: %p", defaults::in_queue);
    if (defaults::Holder::past !== 4'bxxxx || defaults::Holder::rose !== 0 ||
        defaults::Holder::fell !== 0 || defaults::Holder::stable !== 1 ||
        defaults::Holder::changed !== 0)
      $fatal(1, "static property: %b", defaults::Holder::past);
    if (past !== 4'bxxxx || rose !== 0 || fell !== 0 || stable !== 1 ||
        changed !== 0)
      $fatal(1, "module: %b %b %b %b %b", past, rose, fell, stable, changed);
    if (past_element !== 4'bxxxx) $fatal(1, "an element: %b", past_element);
    if (past_of_past !== 4'bxxxx) $fatal(1, "nested: %b", past_of_past);
    if (past_net !== 4'bxxxx) $fatal(1, "a net: %b", past_net);
    if (past_triggered !== 0) $fatal(1, "an event's state");
    if (Holder::past !== 4'bxxxx)
      $fatal(1, "a module's class: %b", Holder::past);
    if (by_function !== 4'bxxxx) $fatal(1, "a function: %b", by_function);
    if (by_call !== 4'bxxxx) $fatal(1, "a call in the operand: %b", by_call);
    if (changed_by_function !== 0) $fatal(1, "a change asked by a function");
    if (early.as_declared !== 4'bxxxx || early.as_constructed !== 4'bxxxx)
      $fatal(1, "a constructor: %b %b", early.as_declared,
             early.as_constructed);
    if (in_a_block !== 4'bxxxx) $fatal(1, "a static local: %b", in_a_block);

    // The same functions answer from the ticks once some have come.
    y = 4;
    #1;
    if (past_y() !== 4'bxxxx) $fatal(1, "before a tick: %b", past_y());
    clk = 1;
    #1 clk = 0;
    y = 7;
    #1;
    if (past_y() !== 4 || past_call() !== 4'b1011)
      $fatal(1, "after a tick: %b %b", past_y(), past_call());
    $display("All checks passed");
  end
endmodule
