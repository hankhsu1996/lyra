// A `disable iff` condition is tested from the start of an attempt to its end
// (LRM 16.12) and an asynchronous abort's at every time step of the evaluation
// it stands over (LRM 16.12.14), whatever the condition reads and wherever that
// is written: through a function, a handle or a virtual interface, and by the
// value an attempt saved. An abort's condition is sampled (LRM 16.5.1), so it
// may hold in the time step of a change or in the one after. Each condition here
// holds only between two ticks.
// None is evaluated before there is an attempt, so a handle may be null until
// then.
interface Bus;
  logic rst = 0;
endinterface

class Holder;
  bit off = 0;
endclass

module Top;
  logic clk = 0, a = 0, en = 1, never = 0;
  bit unused = 0;
  Bus bus ();
  Bus other ();
  virtual Bus vif;
  Holder holder;
  bit pick = 0;
  bit [1:0] lines = 0;

  function automatic bit off(bit x);
    return x || !en;
  endfunction
  function automatic bit nested(bit x);
    return off(x);
  endfunction
  function automatic bit held();
    return holder.off;
  endfunction
  function automatic bit through_vif();
    return vif.rst;
  endfunction
  // Which one is read follows another.
  function automatic bit picked();
    return pick ? lines[1] : lines[0];
  endfunction
  function automatic bit line(int k);
    return lines[k];
  endfunction
  event pulse;
  bit falls = 0, rises = 0;
  function automatic bit both(bit x);
    return x && rises;
  endfunction

  int failed[string];
  function automatic void fails(string form);
    failed[form]++;
  endfunction

  default clocking @(posedge clk); endclocking

  // Each fails at the tick after `a` unless it is over by then.
  assert property (disable iff (off(unused)) a |=> never)
    else fails("disable function");
  assert property (disable iff (nested(unused)) a |=> never)
    else fails("disable nested function");
  assert property (disable iff (held()) a |=> never)
    else fails("disable handle");
  assert property (disable iff (through_vif()) a |=> never)
    else fails("disable function of interface");
  assert property (disable iff (vif.rst) a |=> never)
    else fails("disable interface");
  assert property (disable iff (picked()) a |=> never)
    else fails("disable picked");
  assert property (accept_on (off(unused)) a |=> never)
    else fails("accept function");
  assert property (accept_on (held()) a |=> never)
    else fails("accept handle");
  assert property (accept_on (vif.rst) a |=> never)
    else fails("accept interface");
  assert property (a |-> accept_on (off(unused)) ##1 never)
    else fails("accept under implication");
  assert property (a |-> accept_on (off(unused)) accept_on (vif.rst) ##1 never)
    else fails("accept under accept");
  // Where it is not over by then this one holds.
  assert property (a |-> reject_on (off(unused)) ##1 1)
    else fails("reject function");
  // What is sampled as it is in the time step itself: a constant cast, an
  // event's `triggered`, and what a function reads apart from its arguments
  // (LRM 16.5.1). Of `both` the argument has fallen as the other rises, so it
  // holds in that time step alone, and `falls && rises` in none.
  assert property (accept_on (!const'(en)) a |=> never)
    else fails("accept constant cast");
  assert property (accept_on (pulse.triggered) a |=> never)
    else fails("accept triggered");
  assert property (accept_on (both(falls)) a |=> never)
    else fails("accept argument sampled");
  assert property (accept_on (falls && rises) a |=> never)
    else fails("accept both sampled");
  // This abort stands over what begins a tick later.
  assert property (a |=> accept_on (off(unused)) 1 ##1 never)
    else fails("accept from the next tick");

  // A condition that never holds ends nothing.
  assert property (disable iff (line(3)) a |=> never) else fails("control");
  assert property (accept_on (line(3)) a |=> never) else fails("control");

  Defaults defaults (.*);

  // What an attempt saved says which line it reads: only the one reading the
  // line that rises is over.
  always @(posedge clk) begin
    automatic bit no = 0;
    for (int k = 0; k < 2; k++) begin
      automatic int mine = k;
      assert property (disable iff (line(mine)) a |=> never)
        else fails($sformatf("saved disable %0d", mine));
      assert property (accept_on (line(mine)) a |=> never)
        else fails($sformatf("saved accept %0d", mine));
    end
    assert property (disable iff (off(no)) a |=> never)
      else fails("saved disable function");
  end

  // An `expect` disabled never goes on, and one accepted passes.
  int went_on[string];
  initial begin
    automatic bit no = 0;
    fork
      begin
        expect (disable iff (off(no)) a |=> never) else fails("expect disable");
        went_on["disable"]++;
      end
      begin
        expect (disable iff (vif.rst) a |=> never)
          else fails("expect disable interface");
        went_on["disable interface"]++;
      end
      begin
        expect (accept_on (off(no)) a |=> never) else fails("expect accept");
        went_on["accept"]++;
      end
      begin
        expect (accept_on (both(falls)) a |=> never)
          else fails("expect accept argument sampled");
        went_on["accept argument sampled"]++;
      end
      begin
        expect (disable iff (line(3)) a |=> never) else fails("expect control");
        went_on["control"]++;
      end
    join_none
  end

  int expected[string] = '{
      "control": 2, "reject function": 1, "saved disable 0": 1, "saved accept 0": 1,
      "accept both sampled": 1, "accept from the next tick": 1, "expect control": 1};

  // The clock ticks at 10, 20 and 30, and the conditions hold at 13 alone.
  initial begin
    #5 vif = bus;
    holder = new;
    a = 1;
    #5 clk = 1;
    #1 clk = 0;
    a = 0;
    // What is read from here on is another line and another interface.
    pick = 1;
    vif = other;
    falls = 1;
    #2 en = 0;
    holder.off = 1;
    other.rst = 1;
    lines[1] = 1;
    falls = 0;
    rises = 1;
    ->pulse;
    #1 en = 1;
    holder.off = 0;
    other.rst = 0;
    lines[1] = 0;
    rises = 0;
    #6 clk = 1;
    #5 clk = 0;
    #5 clk = 1;
    #5;
    foreach (failed[form]) begin
      if (!expected.exists(form))
        $fatal(1, "%s: %0d failures, expected none", form, failed[form]);
    end
    foreach (expected[form]) begin
      if (!failed.exists(form) || failed[form] !== expected[form])
        $fatal(1, "%s: not %0d failures", form, expected[form]);
    end
    if (defaults.failed != 0) $fatal(1, "default disable function");
    if (went_on.exists("disable") || went_on.exists("disable interface"))
      $fatal(1, "a disabled expect went on");
    if (!went_on.exists("accept") || !went_on.exists("accept argument sampled"))
      $fatal(1, "an accepted expect did not go on");
    if (!went_on.exists("control")) $fatal(1, "a failed expect did not go on");
    $display("All checks passed");
    $finish;
  end
endmodule

// The same of a condition a scope gives every assertion in it.
module Defaults (
    input logic clk, a, never, en
);
  function automatic bit off();
    return !en;
  endfunction
  default clocking @(posedge clk); endclocking
  default disable iff (off());
  int failed = 0;
  assert property (a |=> never) else failed++;
endmodule
