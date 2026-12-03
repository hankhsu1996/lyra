// Each timing check of a stability window reports a violation when its data
// signal changes inside the window its reference signal and limit define
// (LRM 31.3), and a violation toggles the check's notifier from 0 to 1
// (LRM 31.6). Every check here watches signals of its own, and each sees one
// violation, so each notifier ends at 1:
//   $setup      data at 100, reference at 102, window (97, 102)   (31.3.1)
//   $hold       reference at 100, data at 102, window [100, 105)  (31.3.2)
//   $setuphold  data at 100, reference at 102, setup side         (31.3.3)
//   $removal    data at 100, reference at 102, window (97, 102)   (31.3.4)
//   $recovery   reference at 100, data at 102, window [100, 105)  (31.3.5)
//   $recrem     data at 100, reference at 102, removal side       (31.3.6)
module Checks(
    input wire setup_data, setup_clock,
    input wire hold_data, hold_clock,
    input wire setuphold_data, setuphold_clock,
    input wire removal_clock, removal_clear,
    input wire recovery_clock, recovery_clear,
    input wire recrem_clock, recrem_clear);
  reg setup_notifier = 1'b0;
  reg hold_notifier = 1'b0;
  reg setuphold_notifier = 1'b0;
  reg removal_notifier = 1'b0;
  reg recovery_notifier = 1'b0;
  reg recrem_notifier = 1'b0;

  specify
    $setup(setup_data, posedge setup_clock, 5, setup_notifier);
    $hold(posedge hold_clock, hold_data, 5, hold_notifier);
    $setuphold(posedge setuphold_clock, setuphold_data, 5, 5,
               setuphold_notifier);
    $removal(posedge removal_clear, posedge removal_clock, 5,
             removal_notifier);
    $recovery(posedge recovery_clear, posedge recovery_clock, 5,
              recovery_notifier);
    $recrem(posedge recrem_clear, posedge recrem_clock, 5, 5, recrem_notifier);
  endspecify
endmodule

module Top;
  logic setup_data = 1'b0, setup_clock = 1'b0;
  logic hold_data = 1'b0, hold_clock = 1'b0;
  logic setuphold_data = 1'b0, setuphold_clock = 1'b0;
  logic removal_clock = 1'b0, removal_clear = 1'b0;
  logic recovery_clock = 1'b0, recovery_clear = 1'b0;
  logic recrem_clock = 1'b0, recrem_clear = 1'b0;
  bit finished;

  Checks checks(.*);

  initial begin
    #100;
    setup_data = 1'b1;
    hold_clock = 1'b1;
    setuphold_data = 1'b1;
    removal_clock = 1'b1;
    recovery_clear = 1'b1;
    recrem_clock = 1'b1;
    #2;
    setup_clock = 1'b1;
    hold_data = 1'b1;
    setuphold_clock = 1'b1;
    removal_clear = 1'b1;
    recovery_clock = 1'b1;
    recrem_clear = 1'b1;
    #98;
    if (checks.setup_notifier !== 1'b1)
      $fatal(1, "the $setup notifier was %b, expected 1",
             checks.setup_notifier);
    if (checks.hold_notifier !== 1'b1)
      $fatal(1, "the $hold notifier was %b, expected 1", checks.hold_notifier);
    if (checks.setuphold_notifier !== 1'b1)
      $fatal(1, "the $setuphold notifier was %b, expected 1",
             checks.setuphold_notifier);
    if (checks.removal_notifier !== 1'b1)
      $fatal(1, "the $removal notifier was %b, expected 1",
             checks.removal_notifier);
    if (checks.recovery_notifier !== 1'b1)
      $fatal(1, "the $recovery notifier was %b, expected 1",
             checks.recovery_notifier);
    if (checks.recrem_notifier !== 1'b1)
      $fatal(1, "the $recrem notifier was %b, expected 1",
             checks.recrem_notifier);
    finished = 1'b1;
  end

  final begin
    if (finished !== 1'b1) $fatal(1, "the checks did not all run");
    $display("All checks passed");
  end
endmodule
