// svGetTime, svGetTimeUnit and svGetTimePrecision answer for the scope they are
// given, whichever chain asks (LRM Annex H.13): a module, an interface, a
// generate block, or a package, each by the time unit and precision it
// declares or takes from what encloses it (LRM 3.14.2.3). A null scope is the
// simulation's own unit, one for every caller, a call that has no context
// included, and its two time queries answer alike. The time is the current one
// each time it is asked for, also within one imported task, and one that does
// not fit in the low word takes the high one.
package Pkg;
  timeunit 1us;
  timeprecision 1ns;
  import "DPI-C" context function void probe(
      output real now, output int unit, output int precision);
endpackage

interface Ifc;
  timeunit 1us;
  timeprecision 1ns;
  import "DPI-C" context function void probe(
      output real now, output int unit, output int precision);
endinterface

module Slow;
  timeunit 1us;
  timeprecision 1ns;
  import "DPI-C" context function void probe(
      output real now, output int unit, output int precision);
  import "DPI-C" context function void probe_simulation(
      output longint steps, output real scaled, output int unit,
      output int precision);
endmodule

module Fast;
  timeunit 1ns;
  timeprecision 1ps;
  import "DPI-C" context function void probe(
      output real now, output int unit, output int precision);
  import "DPI-C" context function void probe_simulation(
      output longint steps, output real scaled, output int unit,
      output int precision);
  if (1) begin : block
    import "DPI-C" context function void probe(
        output real now, output int unit, output int precision);
  end
endmodule

module Top;
  timeunit 1ns;
  timeprecision 1ps;

  import "DPI-C" context function void probe_named(
      input string name, output real now, output int unit,
      output int precision);
  import "DPI-C" function longint steps_without_context();
  import "DPI-C" context task ask_wait_ask(output real first, output real then);
  export "DPI-C" task wait_ten;

  Slow slow ();
  Fast fast ();
  Ifc ifc ();

  task wait_ten();
    #10;
  endtask

  real now, first, then, scaled;
  int unit, precision;
  longint steps, steps_elsewhere, steps_later;

  function automatic void check(string what, longint got, longint want);
    if (got !== want) $fatal(1, "%s was %0d, expected %0d", what, got, want);
  endfunction

  function automatic void check_near(string what, real got, real want);
    automatic real margin = 1.0e-6 + 1.0e-9 * want;
    if (!(got > want - margin && got < want + margin))
      $fatal(1, "%s was %f, expected %f", what, got, want);
  endfunction

  function automatic void check_scope(
      string what, real wanted_now, int wanted_unit, int wanted_precision);
    check_near({what, "'s time"}, now, wanted_now);
    check({what, "'s unit"}, unit, wanted_unit);
    check({what, "'s precision"}, precision, wanted_precision);
  endfunction

  initial begin
    #2500;
    slow.probe(now, unit, precision);
    check_scope("the slow module", 2.5, -6, -9);
    fast.probe(now, unit, precision);
    check_scope("the fast module", 2500.0, -9, -12);
    ifc.probe(now, unit, precision);
    check_scope("the interface", 2.5, -6, -9);
    fast.block.probe(now, unit, precision);
    check_scope("the generate block", 2500.0, -9, -12);
    Pkg::probe(now, unit, precision);
    check_scope("the package", 2.5, -6, -9);

    probe_named("Top.slow", now, unit, precision);
    check_scope("the slow module by its name", 2.5, -6, -9);
    probe_named("Top.fast", now, unit, precision);
    check_scope("the fast module by its name", 2500.0, -9, -12);

    // The simulation time unit is the finest precision of the design, 1ps.
    slow.probe_simulation(steps, scaled, unit, precision);
    check("the simulation time", steps, 2500000);
    check_near("the simulation time scaled", scaled, 2500000.0);
    check("the simulation's unit", unit, -12);
    check("the simulation's precision", precision, -12);
    fast.probe_simulation(steps_elsewhere, scaled, unit, precision);
    check("the simulation time from elsewhere", steps_elsewhere, steps);
    check("the simulation time without context", steps_without_context(), steps);

    #0.25;
    fast.probe(now, unit, precision);
    check_near("a time with a fraction", now, 2500.25);
    ask_wait_ask(first, then);
    check_near("the time before an exported task", first, 2500.25);
    check_near("the time after it", then, 2510.25);

    // 10 ms is 10^10 steps, more than the low word holds.
    #9997489.75;
    fast.probe_simulation(steps_later, scaled, unit, precision);
    check("a time past the low word", steps_later, 64'd10000000000);
    $display("All checks passed");
  end
endmodule
