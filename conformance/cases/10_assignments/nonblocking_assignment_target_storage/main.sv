// A nonblocking assignment may write any variable that is not automatic (LRM
// 10.4.2): one a package declares, a static variable of a subroutine or of a
// procedure's block, a member of an interface instance reached through an
// interface port, and a variable a `ref` port is bound to (LRM 23.3.3.2). Each
// is written at the end of the time step, wherever the procedure making the
// assignment stands, and the procedure may have ended by then. The update is
// an assignment to the variable like any other: a process waiting on it is
// woken (LRM 4.3), and while a force or a procedural continuous assignment
// holds the variable, the update does not change it (LRM 10.6.1, 10.6.2).
package Counters;
  int total = 1;
endpackage

interface Bus;
  logic [7:0] data = 8'h00;
endinterface

module Child (ref int bound, Bus port);
  int bound_before_update;
  logic [7:0] port_before_update;

  initial begin
    bound <= 21;
    port.data <= 8'h22;
    bound_before_update = bound;
    port_before_update = port.data;
  end
endmodule

module Top;
  int x = 20;
  Bus bus ();
  Child child (.bound(x), .port(bus));

  int total_before_update;
  int kept_before_update;
  int kept_after_update;
  int static_before_update;
  int static_after_update;
  bit bound_woken = 1'b0;
  bit port_woken = 1'b0;

  int forced = 1;
  int pinned = 1;
  int forced_during;
  int forced_after_release;
  int pinned_during;

  initial @(x) bound_woken = 1'b1;
  initial @(bus.data) port_woken = 1'b1;

  initial begin
    force forced = 7;
    forced <= 9;
    assign pinned = 3;
    pinned <= 4;
    #1 forced_during = forced;
    pinned_during = pinned;
    release forced;
    deassign pinned;
    forced_after_release = forced;
  end

  // A variable of a static task, which one storage holds for every call.
  task count();
    static int calls = 0;
    calls <= calls + 1;
    static_before_update = calls;
    #1 static_after_update = calls;
  endtask

  // A block's variable in a procedure that ends at once.
  initial begin : ends_at_once
    int kept;
    kept = 4;
    kept <= 5;
    kept_before_update = kept;
  end

  initial begin
    Counters::total <= 2;
    total_before_update = Counters::total;
    count();
    #1 kept_after_update = ends_at_once.kept;
  end

  final begin
    if (total_before_update !== 1)
      $fatal(1, "total_before_update was %0d, expected 1",
             total_before_update);
    if (Counters::total !== 2)
      $fatal(1, "Counters::total was %0d, expected 2", Counters::total);
    if (kept_before_update !== 4)
      $fatal(1, "kept_before_update was %0d, expected 4", kept_before_update);
    if (kept_after_update !== 5)
      $fatal(1, "kept_after_update was %0d, expected 5", kept_after_update);
    if (static_before_update !== 0)
      $fatal(1, "static_before_update was %0d, expected 0",
             static_before_update);
    if (static_after_update !== 1)
      $fatal(1, "static_after_update was %0d, expected 1",
             static_after_update);
    if (child.bound_before_update !== 20)
      $fatal(1, "child.bound_before_update was %0d, expected 20",
             child.bound_before_update);
    if (x !== 21) $fatal(1, "x was %0d, expected 21", x);
    if (child.port_before_update !== 8'h00)
      $fatal(1, "child.port_before_update was %h, expected 00",
             child.port_before_update);
    if (bus.data !== 8'h22) $fatal(1, "bus.data was %h, expected 22", bus.data);
    if (bound_woken !== 1'b1)
      $fatal(1, "a wait on x was not woken by the update through the ref port");
    if (port_woken !== 1'b1)
      $fatal(1, "a wait on bus.data was not woken by the update through the port");
    if (forced_during !== 7)
      $fatal(1, "forced_during was %0d, expected 7", forced_during);
    if (forced_after_release !== 7)
      $fatal(1, "forced_after_release was %0d, expected 7",
             forced_after_release);
    if (pinned_during !== 3)
      $fatal(1, "pinned_during was %0d, expected 3", pinned_during);
    $display("All checks passed");
  end
endmodule
