// Each timing check of a clock or control signal reports a violation when the
// time between two of its events breaks its limit (LRM 31.4), and a violation
// toggles the check's notifier from 0 to 1 (LRM 31.6). Every check here
// watches signals of its own, and each sees one violation, so each notifier
// ends at 1:
//   $skew      reference at 100, data at 110, 10 > 5             (31.4.1)
//   $timeskew  reference at 100, no data, 5 elapse unanswered     (31.4.2)
//   $fullskew  reference at 100, no data, 5 elapse unanswered     (31.4.3)
//   $width     rise at 100, fall at 102, 0 < 2 < 5                (31.4.4)
//   $period    rise at 100, rise at 104, 4 < 10                   (31.4.5)
//   $nochange  high from 100 to 104, data at 102 inside it        (31.4.6)
module Checks(
    input wire skew_reference, skew_data,
    input wire timeskew_reference, timeskew_data,
    input wire fullskew_reference, fullskew_data,
    input wire width_signal,
    input wire period_signal,
    input wire nochange_reference, nochange_data);
  reg skew_notifier = 1'b0;
  reg timeskew_notifier = 1'b0;
  reg fullskew_notifier = 1'b0;
  reg width_notifier = 1'b0;
  reg period_notifier = 1'b0;
  reg nochange_notifier = 1'b0;

  specify
    $skew(posedge skew_reference, posedge skew_data, 5, skew_notifier);
    $timeskew(posedge timeskew_reference, posedge timeskew_data, 5,
              timeskew_notifier);
    $fullskew(posedge fullskew_reference, posedge fullskew_data, 5, 5,
              fullskew_notifier);
    $width(posedge width_signal, 5, 0, width_notifier);
    $period(posedge period_signal, 10, period_notifier);
    $nochange(posedge nochange_reference, nochange_data, 0, 0,
              nochange_notifier);
  endspecify
endmodule

module Top;
  logic skew_reference = 1'b0, skew_data = 1'b0;
  logic timeskew_reference = 1'b0, timeskew_data = 1'b0;
  logic fullskew_reference = 1'b0, fullskew_data = 1'b0;
  logic width_signal = 1'b0;
  logic period_signal = 1'b0;
  logic nochange_reference = 1'b0, nochange_data = 1'b0;
  bit finished;

  Checks checks(.*);

  initial begin
    #100;
    skew_reference = 1'b1;
    timeskew_reference = 1'b1;
    fullskew_reference = 1'b1;
    width_signal = 1'b1;
    period_signal = 1'b1;
    nochange_reference = 1'b1;
    #2;
    width_signal = 1'b0;
    period_signal = 1'b0;
    nochange_data = 1'b1;
    #2;
    period_signal = 1'b1;
    nochange_reference = 1'b0;
    #6;
    skew_data = 1'b1;
    #90;
    if (checks.skew_notifier !== 1'b1)
      $fatal(1, "the $skew notifier was %b, expected 1", checks.skew_notifier);
    if (checks.timeskew_notifier !== 1'b1)
      $fatal(1, "the $timeskew notifier was %b, expected 1",
             checks.timeskew_notifier);
    if (checks.fullskew_notifier !== 1'b1)
      $fatal(1, "the $fullskew notifier was %b, expected 1",
             checks.fullskew_notifier);
    if (checks.width_notifier !== 1'b1)
      $fatal(1, "the $width notifier was %b, expected 1",
             checks.width_notifier);
    if (checks.period_notifier !== 1'b1)
      $fatal(1, "the $period notifier was %b, expected 1",
             checks.period_notifier);
    if (checks.nochange_notifier !== 1'b1)
      $fatal(1, "the $nochange notifier was %b, expected 1",
             checks.nochange_notifier);
    finished = 1'b1;
  end

  final begin
    if (finished !== 1'b1) $fatal(1, "the checks did not all run");
    $display("All checks passed");
  end
endmodule
