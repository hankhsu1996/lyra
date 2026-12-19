// A nonblocking assignment may write any variable that is not automatic (LRM
// 10.4.2): one a package declares, a static variable of a subroutine or of a
// procedure's block, a member of an interface instance reached through an
// interface port, a variable a `ref` port is bound to (LRM 23.3.3.2), and a
// property of the object a method runs on, its own or one it inherits, named
// bare or through `this` or `super` (LRM 8.5, 8.11, 8.15). Each is written at
// the end of the time step, wherever the procedure making the assignment
// stands, and the procedure may have ended by then; an object whose last handle
// is dropped first still takes the update. The update is an assignment to the
// variable like any other: a process waiting on it is woken (LRM 4.3), and
// while a force or a procedural continuous assignment holds the variable, the
// update does not change it (LRM 10.6.1, 10.6.2).
package Counters;
  int total = 1;
endpackage

class Kept;
  int inherited = 0;
  int through_super = 0;
endclass

class Holder extends Kept;
  logic [15:0] cand = 16'h0000;
  logic [7:0] slots[4] = '{default: 8'h00};
  logic [15:0] parts = 16'h0000;
  logic [3:0] high = 4'h0;
  logic [3:0] low = 4'h0;
  int spelled_out = 0;
  int by_function = 0;
  int delayed = 0;
  int on_event = 0;
  int in_fork = 0;
  int built = 0;
  int built_before_update;
  event go;

  function new();
    built <= 6;
    built_before_update = built;
  endfunction

  task bare();
    cand <= 16'h00ff;
  endtask

  task spelled();
    this.spelled_out <= 3;
  endtask

  function void from_function();
    by_function <= 4;
  endfunction

  task element(int at);
    slots[at] <= 8'h44;
  endtask

  task part();
    parts[3:0] <= 4'h9;
  endtask

  task joined();
    {high, low} <= 8'h5a;
  endtask

  task inherit();
    inherited <= 10;
    super.through_super <= 11;
  endtask

  task after_delay();
    delayed <= #2 7;
  endtask

  task after_event();
    on_event <= @(go) 8;
  endtask

  task from_fork();
    fork
      in_fork <= 9;
    join_none
  endtask
endclass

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

  Holder holder;
  Holder dropped;
  logic [15:0] cand_before_update;
  bit cand_woken = 1'b0;

  initial begin
    holder = new;
    fork
      @(holder.cand) cand_woken = 1'b1;
    join_none
    holder.bare();
    cand_before_update = holder.cand;
    holder.spelled();
    holder.from_function();
    holder.element(2);
    holder.part();
    holder.joined();
    holder.inherit();
    holder.after_delay();
    holder.after_event();
    holder.from_fork();
    dropped = new;
    dropped.bare();
    dropped = null;
    #1 ->holder.go;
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
    if (cand_before_update !== 16'h0000)
      $fatal(1, "cand_before_update was %h, expected 0000", cand_before_update);
    if (holder.cand !== 16'h00ff)
      $fatal(1, "holder.cand was %h, expected 00ff", holder.cand);
    if (cand_woken !== 1'b1)
      $fatal(1, "a wait on holder.cand was not woken by the update");
    if (holder.spelled_out !== 3)
      $fatal(1, "holder.spelled_out was %0d, expected 3", holder.spelled_out);
    if (holder.by_function !== 4)
      $fatal(1, "holder.by_function was %0d, expected 4", holder.by_function);
    if (holder.slots[2] !== 8'h44)
      $fatal(1, "holder.slots[2] was %h, expected 44", holder.slots[2]);
    if (holder.parts !== 16'h0009)
      $fatal(1, "holder.parts was %h, expected 0009", holder.parts);
    if (holder.high !== 4'h5 || holder.low !== 4'ha)
      $fatal(1, "holder.high and holder.low were %h %h, expected 5 a",
             holder.high, holder.low);
    if (holder.inherited !== 10)
      $fatal(1, "holder.inherited was %0d, expected 10", holder.inherited);
    if (holder.through_super !== 11)
      $fatal(1, "holder.through_super was %0d, expected 11",
             holder.through_super);
    if (holder.delayed !== 7)
      $fatal(1, "holder.delayed was %0d, expected 7", holder.delayed);
    if (holder.on_event !== 8)
      $fatal(1, "holder.on_event was %0d, expected 8", holder.on_event);
    if (holder.in_fork !== 9)
      $fatal(1, "holder.in_fork was %0d, expected 9", holder.in_fork);
    if (holder.built_before_update !== 0)
      $fatal(1, "holder.built_before_update was %0d, expected 0",
             holder.built_before_update);
    if (holder.built !== 6)
      $fatal(1, "holder.built was %0d, expected 6", holder.built);
    $display("All checks passed");
  end
endmodule
