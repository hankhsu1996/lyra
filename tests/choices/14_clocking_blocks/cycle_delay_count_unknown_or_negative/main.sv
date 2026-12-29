// LRM 14.11 has a cycle delay's count evaluate "to a non-negative integer
// value" and says nothing of one holding an x or z bit or of a negative one.
// Lyra takes each as a count of zero, as LRM 12.7.2 does for a repeat loop's,
// so it does what `##0` does: a procedural delay goes on at once where the
// block's event has occurred in the time step and otherwise waits for the next
// one, and a synchronous drive is as if it stated no cycle delay.
interface Bus (input logic clk);
  logic [7:0] v = 0;
  clocking cb @(posedge clk);
    output v;
  endclocking
endinterface

module Top;
  logic clk = 0;
  always #10 clk = ~clk;  // rises at 10, 30, 50, ...

  logic [3:0] with_x = 4'b1x01;
  logic [3:0] with_z = 4'b0z10;
  int negative = -2;

  logic [7:0] x = 0, z = 0, n = 0;
  default clocking cb @(posedge clk);
    output x, z, n;
  endclocking

  time x_between = 0, x_at_event = 0;
  time z_between = 0, z_at_event = 0;
  time n_between = 0, n_at_event = 0;
  bit delays_done = 0;
  initial begin
    #5;
    ##(with_x);
    x_between = $time;   // 10
    ##(with_x);
    x_at_event = $time;  // still 10
    #5;
    ##(with_z);
    z_between = $time;   // 30
    ##(with_z);
    z_at_event = $time;  // still 30
    #5;
    ##(negative);
    n_between = $time;   // 50
    ##(negative);
    n_at_event = $time;  // still 50
    delays_done = 1;
  end

  logic [7:0] x_at_9, z_at_9, n_at_9, x_at_11, z_at_11, n_at_11;
  logic [7:0] x_at_31, z_at_31, n_at_31;
  bit drives_done = 0;
  initial begin
    #5;
    cb.x <= ##(with_x) 8'h01;  // each lands at 10
    cb.z <= ##(with_z) 8'h02;
    cb.n <= ##(negative) 8'h03;
    #4;
    x_at_9 = x;
    z_at_9 = z;
    n_at_9 = n;
    #2;
    x_at_11 = x;
    z_at_11 = z;
    n_at_11 = n;
    @(cb);                     // 30, where each lands at once
    cb.x <= ##(with_x) 8'h11;
    cb.z <= ##(with_z) 8'h12;
    cb.n <= ##(negative) 8'h13;
    #1;
    x_at_31 = x;
    z_at_31 = z;
    n_at_31 = n;
    drives_done = 1;
  end

  // The same count on a drive of a block another scope declares, reached by an
  // instance's name and through a virtual interface.
  Bus named (clk);
  Bus handled (clk);
  virtual Bus handle = handled;
  logic [7:0] named_at_9, named_at_11, handled_at_9, handled_at_11;
  bit reached_done = 0;
  initial begin
    #5;
    named.cb.v <= ##(with_x) 8'h21;  // each lands at 10
    handle.cb.v <= ##(negative) 8'h22;
    #4;
    named_at_9 = named.v;
    handled_at_9 = handled.v;
    #2;
    named_at_11 = named.v;
    handled_at_11 = handled.v;
    reached_done = 1;
  end

  initial #400 $finish;

  final begin
    if (!delays_done) $fatal(1, "the delays did not all end");
    if (x_between !== 10) $fatal(1, "an x count from 5 ended at %0t, expected 10", x_between);
    if (x_at_event !== 10) $fatal(1, "an x count at an event ended at %0t, expected 10", x_at_event);
    if (z_between !== 30) $fatal(1, "a z count from 15 ended at %0t, expected 30", z_between);
    if (z_at_event !== 30) $fatal(1, "a z count at an event ended at %0t, expected 30", z_at_event);
    if (n_between !== 50) $fatal(1, "a negative count from 35 ended at %0t, expected 50", n_between);
    if (n_at_event !== 50) $fatal(1, "a negative count at an event ended at %0t, expected 50", n_at_event);

    if (!drives_done) $fatal(1, "the drives were not all made");
    if (x_at_9 !== 0) $fatal(1, "a drive by an x count landed before the event: %h", x_at_9);
    if (z_at_9 !== 0) $fatal(1, "a drive by a z count landed before the event: %h", z_at_9);
    if (n_at_9 !== 0) $fatal(1, "a drive by a negative count landed before the event: %h", n_at_9);
    if (x_at_11 !== 8'h01) $fatal(1, "after the event an x count left %h, expected 01", x_at_11);
    if (z_at_11 !== 8'h02) $fatal(1, "after the event a z count left %h, expected 02", z_at_11);
    if (n_at_11 !== 8'h03) $fatal(1, "after the event a negative count left %h, expected 03", n_at_11);
    if (x_at_31 !== 8'h11) $fatal(1, "at an event an x count left %h, expected 11", x_at_31);
    if (z_at_31 !== 8'h12) $fatal(1, "at an event a z count left %h, expected 12", z_at_31);
    if (n_at_31 !== 8'h13) $fatal(1, "at an event a negative count left %h, expected 13", n_at_31);

    if (!reached_done) $fatal(1, "the drives of the instances' blocks were not all made");
    if (named_at_9 !== 0) $fatal(1, "an instance's block driven by an x count landed early: %h", named_at_9);
    if (handled_at_9 !== 0) $fatal(1, "a virtual interface's block driven by a negative count landed early: %h", handled_at_9);
    if (named_at_11 !== 8'h21) $fatal(1, "an instance's block driven by an x count held %h, expected 21", named_at_11);
    if (handled_at_11 !== 8'h22) $fatal(1, "a virtual interface's block driven by a negative count held %h, expected 22", handled_at_11);
    $display("All checks passed");
  end
endmodule
