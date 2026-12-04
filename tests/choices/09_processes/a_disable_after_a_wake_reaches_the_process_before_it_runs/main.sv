// LRM 4.7 lets a tool suspend a procedure between two statements that hold no
// time control, so that a process the first statement woke runs before the
// second, or not; Lyra runs a procedure on until it reaches a time control. So
// a procedure that triggers an event and then disables the block a process
// waits on that event inside reaches the process after the event made it ready
// and before it runs: it runs nothing more of the block, and resumes at the
// statement following it (LRM 9.6.2). Likewise a disable of a block and then of
// the block it is nested in both reach the process inside before it regains
// control, so it resumes after the outer one and runs nothing between them.
module Top;
  event woke;
  event never;

  int woken_went_on;
  int woken_left_at = -1;

  int after_inner;
  int after_outer_at = -1;

  initial begin
    begin : woken_block
      @woke;
      woken_went_on = 1;
    end
    woken_left_at = $time;
  end

  initial begin
    begin : outer
      begin : inner
        @never;
      end
      after_inner = 1;
    end
    after_outer_at = $time;
  end

  initial begin
    #1;
    ->woke;
    disable woken_block;

    #1;
    disable outer.inner;
    disable outer;
  end

  final begin
    if (woken_went_on !== 0)
      $fatal(1, "a process disabled while ready ran on inside its block");
    if (woken_left_at !== 1)
      $fatal(1, "a process disabled while ready left its block at %0d, expected 1",
             woken_left_at);
    if (after_inner !== 0)
      $fatal(1, "a process ran on past the inner block when the outer was disabled too");
    if (after_outer_at !== 2)
      $fatal(1, "a process left the outer block at %0d, expected 2", after_outer_at);
    $display("All checks passed");
  end
endmodule
