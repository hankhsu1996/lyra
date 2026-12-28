// What ends an attempt of a procedural assertion may read what the instance
// saved (LRM 16.14.6.1), so attempts begun together end apart: at an abort
// condition that comes to hold between two ticks (LRM 16.12.14), at one a
// recursive property tests at each tick it goes on to (LRM 16.12.17), and at
// the end of the run, where the statement chosen names what was saved. An
// instance that has matured is ended by none of what ends an attempt: a Kill
// flushes only one yet to mature, and one that waits for its clock while the
// assertion is off begins only if the assertion is on again by that tick (LRM
// 20.11).
module Top;
  localparam int kMany = 70;

  logic clk = 0;
  logic yes = 1;
  logic never = 0;
  logic [kMany-1:0] stop = '0;

  function automatic logic [kMany-1:0] every(int step);
    for (int i = 0; i < kMany; i++) every[i] = i % step == 0;
  endfunction

  logic [kMany-1:0] accepted = '0;
  logic [kMany-1:0] refused = '0;
  logic [kMany-1:0] stopped = '0;
  logic [kMany-1:0] held = '0;
  logic [kMany-1:0] unfinished = '0;
  int unasked = 0;
  int killed[$];
  int off[$];
  int back_on[$];

  property goes_on(i);
    reject_on (stop[i]) yes and (1 |=> goes_on(i));
  endproperty

  initial begin : queued
    automatic int i;
    #1;
    for (i = 0; i < kMany; i++) begin
      p_between: assert property (@(posedge clk)
        accept_on (stop[i]) yes ##1 yes ##1 never)
        accepted[i] = 1;
        else refused[i] = 1;
      p_recursive: assert property (@(posedge clk) goes_on(i)) held[i] = 1;
        else stopped[i] = 1;
      p_strong: assert property (@(posedge clk) strong(yes ##100 yes))
        unasked++;
        else unfinished[i] = 1;
    end
    for (i = 0; i < 3; i++) begin : each
      p_killed: assert property (@(posedge clk) never) else killed.push_back(i);
      p_off: assert property (@(posedge clk) never) else off.push_back(i);
      p_back_on: assert property (@(posedge clk) never)
        else back_on.push_back(i);
    end
  end

  initial begin
    #2;
    $assertkill(0, queued.each.p_killed);
    $asserton(0, queued.each.p_killed);
    $assertoff(0, queued.each.p_off);
    $assertoff(0, queued.each.p_back_on);
    #1 $asserton(0, queued.each.p_back_on);
    #2 clk = 1;
    #1 clk = 0;
    $asserton(0, queued.each.p_off);
    // The attempts have been through one tick, and are not at another.
    #2 stop = every(3);
    #1 stop = '0;
    repeat (4) begin
      #5 clk = 1;
      #5 clk = 0;
    end
    #1;
    if (accepted !== every(3) || refused !== ~every(3))
      $fatal(1, "between ticks: %b accepted, %b refused", accepted, refused);
    if (stopped !== every(3)) $fatal(1, "recursive: %b stopped", stopped);
    if (held !== '0) $fatal(1, "recursive: %b ahead of the end", held);
    if (killed.size() != 3 || killed[0] + killed[1] + killed[2] != 3)
      $fatal(1, "matured ahead of a Kill: %p", killed);
    if (off.size() != 0) $fatal(1, "begun while off: %p", off);
    if (back_on.size() != 3 || back_on[0] + back_on[1] + back_on[2] != 3)
      $fatal(1, "on again by the tick: %p", back_on);
    $finish;
  end

  final begin
    if (held !== ~every(3)) $fatal(1, "recursive: %b held at the end", held);
    if (unfinished !== '1 || unasked !== 0)
      $fatal(1, "strong at the end: %b failed", unfinished);
    $display("All checks passed");
  end
endmodule
