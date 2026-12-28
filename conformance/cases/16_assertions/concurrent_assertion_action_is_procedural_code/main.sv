// A concurrent assertion's pass and fail statements are any procedural
// statement but a concurrent assertion (LRM 16.3, 16.14.1), and their code is
// scheduled in the Reactive region (LRM 4.4.2.6). So an action may wait,
// declare variables and disable a named block. Every attempt selects its own
// action, so actions that wait run side by side: the one started at 5 is still
// waiting when the one started at 15 begins. A variable declared automatic is
// each run's own, and one declared in the block without a lifetime is static,
// as in any static block, so every run shares it (LRM 6.21), and so does one
// declared in a block named inside it. A block named inside an action is ended
// by a disable as one in a procedure is (LRM 9.6.2), whether the action
// disables it or a procedure does while several runs of the action wait there.
//
// An attempt still pending when the run ends is owed the answer its statement
// demanded of a pending result, which for an assert is that it holds, and that
// runs its pass statement before the final procedures (LRM 16.12.2). No time
// passes after the end, so what it waits for never comes.
module Top;
  logic clk = 0;
  logic low = 0;
  logic high = 1;

  typedef int ints_t[$];

  int started[$];
  int resumed[$];
  int resumed_with[$];
  int resumed_sharing[$];
  int counted[$];
  int cover_resumed[$];

  int watched = 0;
  int disabled_at = -1;
  int pending_ran = 0;
  int pending_resumed = 0;

  // Rising edges at 5, 15, 25 and 35.
  initial repeat (8) #5 clk = ~clk;

  a_waits: assert property (@(posedge clk) low) else begin
    automatic int mine;
    int shared;
    mine = $time;
    shared = $time;
    started.push_back(mine);
    begin : counting
      int runs;
      runs = runs + 1;
      counted.push_back(runs);
    end
    #12;
    resumed.push_back($time);
    resumed_with.push_back(mine);
    resumed_sharing.push_back(shared);
  end

  initial begin : blk
    #20 watched = 1;
  end

  a_stops: assert property (@(posedge clk) low) else begin
    if (disabled_at < 0) begin
      disabled_at = $time;
      disable blk;
    end
  end

  c_waits: cover property (@(posedge clk) high) begin
    #1 cover_resumed.push_back($time);
  end

  int own_tails = 0;
  int own_left[$];
  c_own: cover property (@(posedge clk) high) begin
    begin : in_action
      if ($time > 10) disable in_action;
      own_tails++;
    end
    own_left.push_back($time);
  end

  int held_tails = 0;
  int held_left[$];
  c_held: cover property (@(posedge clk) high) begin
    begin : held_in_action
      #50;
      held_tails++;
    end
    held_left.push_back($time);
  end
  initial #17 disable c_held.held_in_action;

  a_pending: assert property (@(posedge clk) high ##10 high) begin
    pending_ran = pending_ran + 1;
    #1 pending_resumed = pending_resumed + 1;
  end

  final begin
    if (started != ints_t'{5, 15, 25, 35})
      $fatal(1, "fail actions started at %p, expected 5 15 25 35", started);
    if (resumed != ints_t'{17, 27, 37, 47})
      $fatal(1, "fail actions resumed at %p, expected 17 27 37 47", resumed);
    if (resumed_with != ints_t'{5, 15, 25, 35})
      $fatal(1, "fail actions resumed holding %p, expected 5 15 25 35",
             resumed_with);
    if (resumed_sharing != ints_t'{15, 25, 35, 35})
      $fatal(1, "fail actions resumed sharing %p, expected 15 25 35 35",
             resumed_sharing);
    if (counted != ints_t'{1, 2, 3, 4})
      $fatal(1, "a named block's static counted %p, expected 1 2 3 4",
             counted);
    if (disabled_at !== 5)
      $fatal(1, "the disabling action ran at %0d, expected 5", disabled_at);
    if (watched !== 0) $fatal(1, "the disabled block went on to its end");
    if (own_tails !== 1)
      $fatal(1, "own_tails was %0d, expected 1", own_tails);
    if (own_left != ints_t'{5, 15, 25, 35})
      $fatal(1, "actions left their own block at %p, expected 5 15 25 35",
             own_left);
    if (held_left != ints_t'{17, 17, 75, 85})
      $fatal(1, "actions left the held block at %p, expected 17 17 75 85",
             held_left);
    if (held_tails !== 2)
      $fatal(1, "held_tails was %0d, expected 2", held_tails);
    if (cover_resumed != ints_t'{6, 16, 26, 36})
      $fatal(1, "cover statements resumed at %p, expected 6 16 26 36",
             cover_resumed);
    if (pending_ran !== 4)
      $fatal(1, "%0d pending attempts ran their pass statement, expected 4",
             pending_ran);
    if (pending_resumed !== 0)
      $fatal(1, "a pass statement run at the end resumed after it");
    $display("All checks passed");
  end
endmodule
