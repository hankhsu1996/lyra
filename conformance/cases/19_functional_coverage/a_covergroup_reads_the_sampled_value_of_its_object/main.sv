// A covergroup a class embeds may cover any property of the object (LRM 19.4),
// and a coverpoint is an expression (LRM 19.5), so it may be the sampled value
// of one: what the property held in the Preponed region of the time slot the
// covergroup samples in, before anything in the slot wrote it (LRM 16.5.1).
// A past value of a static property is what it held at an earlier tick of the
// clock (LRM 16.9.3). It holds alike for a class a package declares, one a
// module declares, and each specialization of a generic class.
package lib;
  bit clk = 0;

  class Plain;
    bit [3:0] value = 1;
    static bit [3:0] shared = 1;

    covergroup cg @(posedge clk);
      option.per_instance = 1;
      now: coverpoint $sampled(value) {bins low = {[0 : 7]}; bins high = {[8 : 15]};}
      was: coverpoint $past(shared, 1, , @(posedge clk)) {
        bins low = {[1 : 7]}; bins high = {[8 : 15]};
      }
    endgroup

    function new();
      cg = new;
    endfunction
  endclass

  class Generic #(int Last = 7);
    bit [3:0] value = 1;
    static bit [3:0] shared = 1;

    covergroup cg @(posedge clk);
      option.per_instance = 1;
      now: coverpoint $sampled(value) {
        bins low = {[0 : Last]}; bins high = {[Last + 1 : 15]};
      }
      was: coverpoint $past(shared, 1, , @(posedge clk)) {
        bins low = {[1 : Last]}; bins high = {[Last + 1 : 15]};
      }
    endgroup

    function new();
      cg = new;
    endfunction
  endclass
endpackage

module Top;
  import lib::*;

  class Local;
    bit [3:0] value = 1;
    static bit [3:0] shared = 1;

    covergroup cg @(posedge clk);
      option.per_instance = 1;
      now: coverpoint $sampled(value) {bins low = {[0 : 7]}; bins high = {[8 : 15]};}
      was: coverpoint $past(shared, 1, , @(posedge clk)) {
        bins low = {[1 : 7]}; bins high = {[8 : 15]};
      }
    endgroup

    function new();
      cg = new;
    endfunction
  endclass

  Plain plain = new;
  Generic #(7) seven = new;
  Generic #(12) twelve = new;
  Local here = new;

  function automatic void expect_now(string at, real wanted, real twelve_wanted);
    if (plain.cg.now.get_inst_coverage() != wanted)
      $fatal(1, "%s: a package's class covered %0f, expected %0f", at,
             plain.cg.now.get_inst_coverage(), wanted);
    if (here.cg.now.get_inst_coverage() != wanted)
      $fatal(1, "%s: a module's class covered %0f, expected %0f", at,
             here.cg.now.get_inst_coverage(), wanted);
    if (seven.cg.now.get_inst_coverage() != wanted)
      $fatal(1, "%s: a specialization covered %0f, expected %0f", at,
             seven.cg.now.get_inst_coverage(), wanted);
    if (twelve.cg.now.get_inst_coverage() != twelve_wanted)
      $fatal(1, "%s: the other specialization covered %0f, expected %0f", at,
             twelve.cg.now.get_inst_coverage(), twelve_wanted);
  endfunction

  function automatic void expect_was(string at, real wanted, real twelve_wanted);
    if (plain.cg.was.get_inst_coverage() != wanted)
      $fatal(1, "%s: a package's class covered %0f, expected %0f", at,
             plain.cg.was.get_inst_coverage(), wanted);
    if (here.cg.was.get_inst_coverage() != wanted)
      $fatal(1, "%s: a module's class covered %0f, expected %0f", at,
             here.cg.was.get_inst_coverage(), wanted);
    if (seven.cg.was.get_inst_coverage() != wanted)
      $fatal(1, "%s: a specialization covered %0f, expected %0f", at,
             seven.cg.was.get_inst_coverage(), wanted);
    if (twelve.cg.was.get_inst_coverage() != twelve_wanted)
      $fatal(1, "%s: the other specialization covered %0f, expected %0f", at,
             twelve.cg.was.get_inst_coverage(), twelve_wanted);
  endfunction

  function automatic void write(bit [3:0] to);
    plain.value = to;
    here.value = to;
    seven.value = to;
    twelve.value = to;
    Plain::shared = to;
    Local::shared = to;
    Generic #(7)::shared = to;
    Generic #(12)::shared = to;
  endfunction

  initial begin
    // The write and the edge share a slot, so the value sampled is the one
    // before it.
    #5 write(10);
    clk = 1;
    #1 expect_now("first edge", 50.0, 50.0);
    #4 clk = 0;
    // 10 lies in the low bin of the specialization given 12.
    #5 write(14);
    clk = 1;
    #1 expect_now("second edge", 100.0, 50.0);
    // The first edge sampled 1, which is what the second reads as past.
    expect_was("second edge", 50.0, 50.0);
    #4 clk = 0;
    #5 clk = 1;
    #1 expect_now("third edge", 100.0, 100.0);
    expect_was("third edge", 100.0, 50.0);
    #4 clk = 0;
    #5 clk = 1;
    #1 expect_was("fourth edge", 100.0, 100.0);
    $display("All checks passed");
  end
endmodule
