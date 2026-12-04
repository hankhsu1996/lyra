// A disable of a named block resumes every execution inside it at the
// statement following the block (LRM 9.6.2), whatever that execution is doing
// when the disable executes: one waiting inside the block, one whose wait an
// event just satisfied, and one inside a block nested in it. Whether the woken
// one runs on inside the block before the disable executes, and whether the one
// in the nested block runs on past it between a disable of that block and a
// disable of the outer one, is an order LRM 4.7 leaves open; either way each
// leaves its block in the time step the disables execute in. A process that
// left the block goes round its loop, enters the block again and waits there
// afresh, and that wait is an ordinary one, ended by the next event and by
// nothing that happened before it was entered.
module Top;
  event woke;
  event wait_again;
  event never;

  int woken_left_at = -1;

  int rounds;
  int reentered_saw;

  int after_outer_at = -1;

  initial begin
    begin : woken_block
      @woke;
    end
    woken_left_at = $time;
  end

  initial begin
    forever begin : round
      rounds = rounds + 1;
      @wait_again;
      reentered_saw = reentered_saw + 1;
    end
  end

  initial begin
    begin : outer
      begin : inner
        @never;
      end
    end
    after_outer_at = $time;
  end

  initial begin
    #1;
    ->woke;
    disable woken_block;

    #1;
    disable round;
    // It leaves the block, goes round and waits inside it again; only the
    // event after that ends the wait.
    #1;
    ->wait_again;

    #1;
    disable outer.inner;
    disable outer;
  end

  final begin
    if (woken_left_at !== 1)
      $fatal(1, "a process woken as its block was disabled left it at %0d, expected 1",
             woken_left_at);
    if (rounds !== 3)
      $fatal(1, "the looping process went round %0d times, expected 3", rounds);
    if (reentered_saw !== 1)
      $fatal(1, "the block entered again saw %0d events, expected 1",
             reentered_saw);
    if (after_outer_at !== 4)
      $fatal(1, "a process left the outer block at %0d, expected 4", after_outer_at);
    $display("All checks passed");
  end
endmodule
