// What a design built with `--coalesce-comb-updates` answers where its
// `always_comb` procedures are left out of the changes that cannot matter to
// them. Each reader below gives `x & en` with `en` at 0, so a change of `x` runs
// it for nothing, and it is first idled by enough of those. Then its output is
// written over from outside. It writes 0 there again exactly where it would have
// been queued had it been told of every change: where `x` changed since its last
// turn, a change by a combinational procedure being the one that procedure's
// whole execution leaves (LRM 4.5, 9.2.2.2).
module Reader (
    ref logic x,
    input logic en
);
  logic y;
  always_comb y = x & en;
endmodule

// The same through a port that can be forced (LRM 10.6.2, 23.3.3.2).
module PortReader (
    input logic x,
    input logic en
);
  logic y;
  always_comb y = x & en;
endmodule

program Outside;
  initial begin
    Top.idle_all();

    // One stretch of a program changes the input and the output, before
    // anything of the design runs (LRM 24.3.2).
    Top.stepped = ~Top.stepped;
    force Top.by_step.y = 1'b1;
    release Top.by_step.y;
    #1 Top.expect_output("changed beside its output", Top.by_step.y, 1'b0);

    // Each of these writes is a change, though the second undoes the first.
    Top.stepped = ~Top.stepped;
    Top.stepped = ~Top.stepped;
    force Top.by_step.y = 1'b1;
    release Top.by_step.y;
    #1 Top.expect_output("changed there and back", Top.by_step.y, 1'b0);

    // The input stands, so the reader has nothing to run for.
    force Top.by_step.y = 1'b1;
    release Top.by_step.y;
    #1 Top.expect_output("not changed", Top.by_step.y, 1'b1);
    Top.stepped = ~Top.stepped;
    #1 Top.expect_output("changed after its output", Top.by_step.y, 1'b0);

    // A port forced to another value changes, and is another storage.
    Top.idle_all();
    force Top.by_forced.x = ~Top.forced_level;
    force Top.by_forced.y = 1'b1;
    release Top.by_forced.y;
    #1 Top.expect_output("forced beside its output", Top.by_forced.y, 1'b0);
    release Top.by_forced.x;
    #1;

    Top.idle_all();
    Top.checks_within_executions();
    Top.open_all();
    $display("All checks passed");
  end
endprogram

module Top;
  logic en = 1'b0;
  logic stepped = 1'b0;
  Reader by_step (.x(stepped), .en(en));

  // An execution that changes what a reader reads, or changes it and changes it
  // back, and writes over the reader's output in between.
  logic level = 1'b0;
  logic glitch = 1'b0;
  logic over = 1'b0;
  logic inner;
  Reader by_net (.x(inner), .en(en));
  always_comb begin
    inner = level ^ glitch;
    if (over) write_over_by_net();
    inner = level;
  end
  // A task, whose text adds nothing to what the procedure waits for.
  task write_over_by_net;
    force by_net.y = 1'b1;
    release by_net.y;
  endtask

  // The output written over by another process once such an execution changed
  // the input and changed it back.
  logic undone_glitch = 1'b0;
  logic undone;
  Reader by_undone (.x(undone), .en(en));
  always_comb begin
    undone = level ^ undone_glitch;
    undone = level;
  end

  // An execution that changes what drives a port, forces the port to that value,
  // and then writes over the output.
  logic source;
  logic forced_level = 1'b0;
  logic forced_over = 1'b0;
  PortReader by_forced (.x(source), .en(en));
  always_comb begin
    source = forced_level;
    if (forced_over) force_port_and_write_over();
  end
  task force_port_and_write_over;
    force by_forced.x = forced_level;
    force by_forced.y = 1'b1;
    release by_forced.y;
  endtask

  Outside outside ();

  task expect_output(input string what, input logic got, input logic want);
    if (got !== want)
      $fatal(1, "%s: the output is %b, expected %b", what, got, want);
  endtask

  // Enough changes one after another that no reader waits on what makes them.
  task idle_all;
    #1;
    repeat (41) begin
      stepped = ~stepped;
      level = ~level;
      forced_level = ~forced_level;
      #1;
    end
  endtask

  task checks_within_executions;
    // Written over within the execution, the input left as it was.
    glitch = 1'b1;
    over = 1'b1;
    #1 expect_output("changed back within one execution", by_net.y, 1'b1);
    over = 1'b0;
    glitch = 1'b0;
    #1;
    // The same with the input left changed.
    level = ~level;
    #1 expect_output("changed by a later execution", by_net.y, 1'b0);
    idle_all();
    level = ~level;
    over = 1'b1;
    #1 expect_output("left changed by the execution", by_net.y, 1'b0);
    over = 1'b0;
    #1;

    idle_all();
    undone_glitch = ~undone_glitch;
    #0;
    force by_undone.y = 1'b1;
    release by_undone.y;
    #1 expect_output("changed back, then written over", by_undone.y, 1'b1);

    forced_level = ~forced_level;
    forced_over = 1'b1;
    #1 expect_output("changed and then forced", by_forced.y, 1'b0);
    forced_over = 1'b0;
    #1 release by_forced.x;
    #1;
  endtask

  // An idle reader follows its input again once that can matter.
  task open_all;
    idle_all();
    en = 1'b1;
    repeat (3) begin
      #1;
      expect_output("open, stepped", by_step.y, stepped);
      expect_output("open, by an execution", by_net.y, level);
      expect_output("open, by a glitching one", by_undone.y, level);
      expect_output("open, through a port once forced", by_forced.y,
                    forced_level);
      stepped = ~stepped;
      level = ~level;
      forced_level = ~forced_level;
    end
  endtask
endmodule
