// A port connection or a continuous assignment giving a variable the whole of
// another is a process of its own, evaluated once what it reads has changed
// (LRM 23.3.3, 10.3.2, 4.9.1). Lyra evaluates it once the process that wrote
// its operand stops, which the standard allows and does not require (LRM 4.7).
// So its target reads, at every point, what a copy made at that writer's stop
// holds, however the writer reached the variable:
//
//   - a read of the target in the writer's own execution, after the write,
//     reads the value from before it, a write forming an element through a
//     `ref` formal included (LRM 13.5.2);
//   - a value the variable held only between two writes of one execution --
//     made through a task's `ref` formal, a function, or a virtual interface,
//     around a `wait fork` with no child processes, which does not stop (LRM
//     9.6.1), or before a second write a condition chose -- never reaches the
//     target;
//   - a wait the writer stops at on the target itself is reached before the
//     target changes, so the change wakes it (LRM 9.4.2);
//   - a write that is the last thing its execution does before a delay, `#0`
//     included, or before its procedure ends, reaches the target as each
//     change of the variable does.
//
// Where two procedures each write the variable last before stopping in one time
// slot, the target is evaluated after either or after both, so it ends at the
// variable's value and changed at most once for each write.
interface Wires;
  logic [7:0] sig = 8'd0;
endinterface

module Sink (
    input var logic [7:0] i
);
  int changed = 0;
  always @(i) changed++;
endmodule

module Top;
  // Written only by a write its execution stops right after.
  logic [7:0] clk = 8'd0;
  logic [7:0] clk_copy;
  assign clk_copy = clk;
  Sink clk_sink (.i(clk));
  int clk_copy_changed = 0;
  always @(clk_copy) clk_copy_changed++;
  initial begin
    #1;
    forever begin
      #2;
      clk = clk + 8'd1;
    end
  end

  // Written, then read through its targets in the same execution.
  logic [7:0] read_back = 8'd0;
  logic [7:0] read_back_copy;
  assign read_back_copy = read_back;
  Sink read_back_sink (.i(read_back));

  // Written through a task's `ref` formal, a function and a virtual interface,
  // each twice in one execution.
  logic [7:0] by_ref = 8'd0;
  logic [7:0] by_function = 8'd0;
  Wires wires ();
  virtual Wires vif = wires;
  Sink by_ref_sink (.i(by_ref));
  Sink by_function_sink (.i(by_function));
  Sink by_interface_sink (.i(wires.sig));

  // Written twice around a wait that goes on at once, and written again where
  // a condition chooses to.
  logic [7:0] no_stop = 8'd0;
  logic [7:0] chosen = 8'd5;
  bit choose = 1'b1;
  Sink no_stop_sink (.i(no_stop));
  Sink chosen_sink (.i(chosen));

  // An element formed by binding a task's `ref` formal to it, then read
  // through the target before the task stops.
  int formed[int];
  int formed_copy[int];
  assign formed_copy = formed;
  int formed_seen = -1;
  task automatic form(ref int x);
    formed_seen = formed_copy.size();
    x = 1;
    #1;
  endtask
  initial #45 form(formed[5]);

  task automatic pulse(ref logic [7:0] x);
    x = 8'd2;
    x = 8'd0;
  endtask

  function automatic void pulse_by_function();
    by_function = 8'd2;
    by_function = 8'd0;
  endfunction

  // Written, then waited on through its own target.
  logic [7:0] waited = 8'd0;
  logic [7:0] waited_copy;
  assign waited_copy = waited;
  int woken = 0;
  initial begin
    #20;
    repeat (3) begin
      waited = waited + 8'd1;
      @(waited_copy);
      woken++;
    end
  end

  // Written last before `#0`, and last before its procedure ends.
  logic [7:0] zero_delay = 8'd0;
  logic [7:0] at_end = 8'd0;
  Sink zero_delay_sink (.i(zero_delay));
  Sink at_end_sink (.i(at_end));
  initial begin
    #30;
    zero_delay = 8'd7;
    #0;
  end
  initial #31 at_end = 8'd9;

  // Written last by two procedures in one time slot.
  logic [7:0] both = 8'd0;
  logic [7:0] both_copy;
  assign both_copy = both;
  int both_copy_changed = 0;
  always @(both_copy) both_copy_changed++;
  initial #40 both = 8'd2;
  initial #40 both = 8'd0;

  initial begin
    // Every target settles at time zero; count from here.
    #1;
    clk_sink.changed = 0;
    clk_copy_changed = 0;
    read_back_sink.changed = 0;
    by_ref_sink.changed = 0;
    by_function_sink.changed = 0;
    by_interface_sink.changed = 0;
    no_stop_sink.changed = 0;
    chosen_sink.changed = 0;
    zero_delay_sink.changed = 0;
    at_end_sink.changed = 0;
    both_copy_changed = 0;

    #9;
    if (clk_copy !== 8'd4 || clk_sink.i !== 8'd4)
      $fatal(1, "clk's targets read %0d and %0d, expected 4", clk_copy, clk_sink.i);
    if (clk_copy_changed !== 4 || clk_sink.changed !== 4)
      $fatal(1, "clk's targets changed %0d and %0d times, expected 4", clk_copy_changed,
             clk_sink.changed);

    read_back = 8'd5;
    if (read_back_copy !== 8'd0 || read_back_sink.i !== 8'd0)
      $fatal(1, "in the writer's execution, read_back's targets read %0d and %0d, expected 0",
             read_back_copy, read_back_sink.i);
    #1;
    if (read_back_copy !== 8'd5 || read_back_sink.i !== 8'd5 || read_back_sink.changed !== 1)
      $fatal(1, "read_back's targets read %0d and %0d, changed %0d times, expected 5 5 1",
             read_back_copy, read_back_sink.i, read_back_sink.changed);

    pulse(by_ref);
    pulse_by_function();
    vif.sig = 8'd2;
    vif.sig = 8'd0;
    #1;
    if (by_ref_sink.changed !== 0 || by_function_sink.changed !== 0 ||
        by_interface_sink.changed !== 0)
      $fatal(1, "a pulse reached a target: by_ref %0d, by_function %0d, interface %0d",
             by_ref_sink.changed, by_function_sink.changed, by_interface_sink.changed);

    no_stop = 8'd4;
    wait fork;
    no_stop = 8'd0;
    chosen = 8'd0;
    if (choose) chosen = 8'd1;
    #1;
    if (no_stop_sink.changed !== 0)
      $fatal(1, "a value held around an empty wait fork reached the target, %0d changes",
             no_stop_sink.changed);
    if (chosen_sink.i !== 8'd1 || chosen_sink.changed !== 1)
      $fatal(1, "chosen's target reads %0d, changed %0d times, expected 1 1", chosen_sink.i,
             chosen_sink.changed);

    #18;
    if (woken !== 3) $fatal(1, "a wait on waited_copy woke %0d times, expected 3", woken);
    if (waited_copy !== 8'd3) $fatal(1, "waited_copy reads %0d, expected 3", waited_copy);

    #10;
    if (zero_delay_sink.i !== 8'd7 || zero_delay_sink.changed !== 1)
      $fatal(1, "zero_delay's target reads %0d, changed %0d times, expected 7 1",
             zero_delay_sink.i, zero_delay_sink.changed);
    if (at_end_sink.i !== 8'd9 || at_end_sink.changed !== 1)
      $fatal(1, "at_end's target reads %0d, changed %0d times, expected 9 1", at_end_sink.i,
             at_end_sink.changed);

    #10;
    if (both_copy !== both)
      $fatal(1, "both_copy reads %0d, both is %0d", both_copy, both);
    if (both_copy_changed > 2)
      $fatal(1, "both_copy changed %0d times for two writes", both_copy_changed);
    if (formed_seen !== 0 || formed_copy.size() !== 1)
      $fatal(1, "formed's target held %0d entries as the element was formed, %0d after, expected 0 1",
             formed_seen, formed_copy.size());
    $display("All checks passed");
    $finish;
  end
endmodule
