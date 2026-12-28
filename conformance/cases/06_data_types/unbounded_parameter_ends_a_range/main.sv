// A parameter holding `$` stands wherever a literal `$` may, but for a queue's
// select (LRM 6.20.2.1): as the end of a set's range, which it leaves open at
// the type's own end (LRM 11.4.13), as the maximum of a range of clock ticks or
// repetitions (LRM 16.7, 16.9.2, 16.12.11, 16.12.13), handed to a property
// included, and as what a cross's `matches` asks for (LRM 19.6.1.2).
class Draw #(int LAST = 0);
  rand bit [3:0] inside_range;
  rand bit [3:0] weighted;
  constraint c {
    inside_range inside {[14:LAST]};
    weighted dist {[0:12] := 0, [13:LAST] := 1};
  }

  function bit reaches(int asked);
    return asked inside {[5:this.LAST]};
  endfunction
endclass

interface Limited #(parameter int LAST = 0);
endinterface

module Sets #(parameter int FIRST = 0, parameter int LAST = 0);
  int value;

  covergroup Seen;
    option.per_instance = 1;
    point: coverpoint value {
      bins low = {[0:3]};
      bins high = {[4:LAST]};
    }
  endgroup

  function automatic bit in_upper(int asked);
    return asked inside {[5:LAST]};
  endfunction

  function automatic bit in_lower(int asked);
    return asked inside {[FIRST:5]};
  endfunction

  function automatic bit in_case(int asked);
    case (asked) inside
      [5:LAST]: return 1;
      default: return 0;
    endcase
  endfunction

  Seen seen = new;
endmodule

module Crossed #(parameter int EVERY = 1);
  bit [1:0] a;
  bit b;

  covergroup Seen;
    option.per_instance = 1;
    of_a: coverpoint a {
      bins low = {[0:1]};
      bins high = {[2:3]};
    }
    of_b: coverpoint b {bins zero = {0};}
    both: cross of_a, of_b {
      option.cross_retain_auto_bins = 0;
      bins upper = binsof (of_a) with (of_a >= 1) matches EVERY;
    }
  endgroup

  Seen seen = new;
endmodule

module Ticks #(parameter int LAST = 1);
  bit clk, a, b;
  int delayed, handed, repeated, gone_to, eventually_seen, failed;

  property follows(first, last);
    @(posedge clk) a ##[first:last] b;
  endproperty

  cover property (@(posedge clk) a ##[1:LAST] b) delayed++;
  cover property (follows(1, LAST)) handed++;
  cover property (@(posedge clk) a ##1 !b [*1:LAST] ##1 b) repeated++;
  cover property (@(posedge clk) a ##1 b [->1:LAST] ##1 !b) gone_to++;
  cover property (@(posedge clk) a #-# s_eventually [1:LAST] b)
    eventually_seen++;
  assert property (@(posedge clk) a |-> always [1:LAST] !b)
  else failed++;

  task automatic tick(bit next_a, bit next_b);
    a = next_a;
    b = next_b;
    #1 clk = 1;
    #1 clk = 0;
  endtask

  // `b` comes three ticks after `a` and stays for two.
  task automatic run();
    tick(1, 0);
    tick(0, 0);
    tick(0, 0);
    tick(0, 1);
    tick(0, 1);
    tick(0, 0);
  endtask
endmodule

module Top;
  Sets #(1, 7) sets ();
  Sets #($, $) open_sets ();
  Crossed crossed ();
  Crossed #($) open_crossed ();
  Ticks ticks ();
  Ticks #($) open_ticks ();
  Limited #($) limited ();

  initial begin
    static Draw #($) draw = new;
    static virtual Limited #($) held = limited;

    if (draw.reaches(4) !== 0 || draw.reaches(1000) !== 1 ||
        (4 inside {[5:draw.LAST]}) !== 0 || (1000 inside {[5:draw.LAST]}) !== 1)
      $fatal(1, "a range open above by a parameter of a class");
    if ((4 inside {[5:held.LAST]}) !== 0 || (1000 inside {[5:held.LAST]}) !== 1)
      $fatal(1, "a range open above by a parameter of an interface");
    // The operand naming the parameter as a number is never evaluated.
    if (1'b0 && held.LAST == 0) $fatal(1, "an operand after a false one");

    if (sets.in_upper(4) !== 0 || sets.in_upper(7) !== 1 ||
        sets.in_upper(8) !== 0 || sets.in_lower(0) !== 0 ||
        sets.in_case(7) !== 1 || sets.in_case(8) !== 0)
      $fatal(1, "a range ended by a number");
    if (open_sets.in_upper(4) !== 0 || open_sets.in_upper(5) !== 1 ||
        open_sets.in_upper(32'h7FFF_FFFF) !== 1)
      $fatal(1, "a range open above");
    if (open_sets.in_lower(6) !== 0 || open_sets.in_lower(5) !== 1 ||
        open_sets.in_lower(-100) !== 1)
      $fatal(1, "a range open below");
    if (open_sets.in_case(4) !== 0 || open_sets.in_case(1000) !== 1)
      $fatal(1, "a case item open above");

    sets.value = 1000;
    sets.seen.sample();
    open_sets.value = 1000;
    open_sets.seen.sample();
    if (sets.seen.get_inst_coverage() != 0.0 ||
        open_sets.seen.get_inst_coverage() != 50.0)
      $fatal(1, "a bin covered %f and one open above %f",
             sets.seen.get_inst_coverage(), open_sets.seen.get_inst_coverage());

    // The bin of 0 and 1 has a value that passes and one that does not, so it
    // is chosen where one match is asked for and not where every value is.
    crossed.a = 1;
    crossed.seen.sample();
    open_crossed.a = 1;
    open_crossed.seen.sample();
    if (crossed.seen.both.get_inst_coverage() != 100.0 ||
        open_crossed.seen.both.get_inst_coverage() != 0.0)
      $fatal(1, "a cross covered %f, and %f where every value has to match",
             crossed.seen.both.get_inst_coverage(),
             open_crossed.seen.both.get_inst_coverage());
    open_crossed.a = 2;
    open_crossed.seen.sample();
    if (open_crossed.seen.both.get_inst_coverage() != 100.0)
      $fatal(1, "a cross whose every value matches covered %f",
             open_crossed.seen.both.get_inst_coverage());

    repeat (20) begin
      if (draw.randomize() !== 1) $fatal(1, "nothing was drawn");
      if (draw.inside_range < 14 || draw.weighted < 13)
        $fatal(1, "%0d and %0d were drawn", draw.inside_range, draw.weighted);
    end

    ticks.run();
    open_ticks.run();
    #1;
    if (ticks.delayed !== 0 || ticks.handed !== 0 || ticks.repeated !== 0 ||
        ticks.gone_to !== 0 || ticks.eventually_seen !== 0 ||
        ticks.failed !== 0)
      $fatal(1, "a range of ticks ended by a number: %0d %0d %0d %0d %0d %0d",
             ticks.delayed, ticks.handed, ticks.repeated, ticks.gone_to,
             ticks.eventually_seen, ticks.failed);
    if (open_ticks.delayed !== 1 || open_ticks.handed !== 1 ||
        open_ticks.repeated !== 1 || open_ticks.gone_to !== 1 ||
        open_ticks.eventually_seen !== 1 || open_ticks.failed !== 1)
      $fatal(1, "an open range of ticks: %0d %0d %0d %0d %0d %0d",
             open_ticks.delayed, open_ticks.handed, open_ticks.repeated,
             open_ticks.gone_to, open_ticks.eventually_seen,
             open_ticks.failed);
    $display("All checks passed");
  end
endmodule
