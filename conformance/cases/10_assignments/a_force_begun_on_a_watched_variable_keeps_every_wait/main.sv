// A `force` and a `release` change what a variable shows (LRM 10.6.2), and a
// change of what it shows is an event for whatever waits on it (LRM 9.4.2),
// whether the wait began before the variable was first forced or after. A write
// made while it is forced changes nothing shown, so it is no event, and neither
// is a force to the value already shown.
//
// The variable is one procedures assign, which keeps the forced value once
// released, or one a continuous assignment drives, which then shows the driven
// value again. On each an `always_comb` waits for any change of what it reads,
// and it is either all that waits on the variable, or an `always` procedure
// waits as well, with a process of each kind from time zero and another from
// after the first force: for any change of the variable, for a rising edge of
// it, which is one of its least significant bit, for a change of one of its
// bits, and for a change of an expression reading it. Each step is a time step
// of its own that begins with every wait begun, so each wait counts one event
// for a step that changed what it reads and none for any other.
module Watched #(bit Driven = 0, bit EveryKind = 0)();
  logic [7:0] source = 0;
  logic [7:0] value;
  if (Driven) assign value = source;

  logic [7:0] copied;
  always_comb copied = value;

  int always_woken = 0;
  if (EveryKind) always @(value) always_woken++;

  // Of the processes waiting from time zero, and of the ones begun later.
  bit later = 0;
  int changes[2] = '{0, 0};
  int rises[2] = '{0, 0};
  int bit_changes[2] = '{0, 0};
  int sum_changes[2] = '{0, 0};
  for (genvar k = 0; k < (EveryKind ? 2 : 0); k++) begin : g_waits
    initial begin
      if (k == 1) @(posedge later);
      forever @(value) changes[k]++;
    end
    initial begin
      if (k == 1) @(posedge later);
      forever @(posedge value) rises[k]++;
    end
    initial begin
      if (k == 1) @(posedge later);
      forever @(value[3]) bit_changes[k]++;
    end
    initial begin
      if (k == 1) @(posedge later);
      forever @(value + 8'd1) sum_changes[k]++;
    end
  end

  logic [7:0] shown_before;
  int expected_changes[2] = '{0, 0};
  int expected_rises[2] = '{0, 0};
  int expected_bit_changes[2] = '{0, 0};

  // Counts from here, whatever each process met before.
  function automatic void start(logic [7:0] shown);
    shown_before = shown;
    always_woken = 0;
    changes = '{0, 0};
    rises = '{0, 0};
    bit_changes = '{0, 0};
    sum_changes = '{0, 0};
  endfunction

  function automatic void check(string step, logic [7:0] shown);
    for (int k = 0; k < (later ? 2 : 1); k++) begin
      if (shown !== shown_before) expected_changes[k]++;
      if (shown[0] === 1 && shown_before[0] === 0) expected_rises[k]++;
      if (shown[3] !== shown_before[3]) expected_bit_changes[k]++;
    end
    shown_before = shown;
    if (value !== shown || copied !== shown)
      $fatal(1, "%m: after %s it shows %h and its copy %h, expected %h", step,
             value, copied, shown);
    if (!EveryKind) return;
    if (always_woken !== expected_changes[0])
      $fatal(1, "%m: after %s its always procedure ran %0d times, expected %0d",
             step, always_woken, expected_changes[0]);
    if (changes !== expected_changes || sum_changes !== expected_changes)
      $fatal(1, "%m: after %s its changes counted %p and %p, expected %p", step,
             changes, sum_changes, expected_changes);
    if (rises !== expected_rises)
      $fatal(1, "%m: after %s its rises counted %p, expected %p", step, rises,
             expected_rises);
    if (bit_changes !== expected_bit_changes)
      $fatal(1, "%m: after %s its bit counted %p, expected %p", step,
             bit_changes, expected_bit_changes);
  endfunction
endmodule

module Steps #(bit EveryKind = 0)(output bit done);
  Watched #(.Driven(0), .EveryKind(EveryKind)) kept();
  Watched #(.Driven(1), .EveryKind(EveryKind)) driven();

  task automatic give(logic [7:0] value);
    kept.value = value;
    driven.source = value;
  endtask
  task automatic check(
      string step, logic [7:0] kept_shows, logic [7:0] driven_shows);
    #1;
    kept.check(step, kept_shows);
    driven.check(step, driven_shows);
  endtask

  initial begin
    give(8'h00);
    #1;
    kept.start(8'h00);
    driven.start(8'h00);

    give(8'h10);
    check("a write before any force", 8'h10, 8'h10);
    force kept.value = 8'h09;
    force driven.value = 8'h09;
    check("the first force", 8'h09, 8'h09);

    kept.later = 1;
    driven.later = 1;
    #1;
    give(8'h56);
    check("a write beneath a force", 8'h09, 8'h09);
    force kept.value = 8'h09;
    force driven.value = 8'h09;
    check("a force to the value shown", 8'h09, 8'h09);
    release kept.value;
    release driven.value;
    check("a release", 8'h09, 8'h56);
    give(8'h01);
    check("a write once released", 8'h01, 8'h01);
    give(8'h01);
    check("an equal write once released", 8'h01, 8'h01);
    give(8'h0a);
    check("a write of another value", 8'h0a, 8'h0a);
    force kept.value = 8'h03;
    force driven.value = 8'h03;
    check("a second force", 8'h03, 8'h03);
    release kept.value;
    release driven.value;
    check("a second release", 8'h03, 8'h0a);
    done = 1;
  end
endmodule

module Top;
  bit alone_done;
  bit every_kind_done;
  Steps #(.EveryKind(0)) alone(.done(alone_done));
  Steps #(.EveryKind(1)) every_kind(.done(every_kind_done));

  initial begin
    wait (alone_done && every_kind_done);
    $display("All checks passed");
  end
endmodule
