// A process that `kill` ended executes nothing further (LRM 9.7), so a block it
// was inside is executed by it no more: a disable of the block then ends the
// block for the processes still inside it and has no effect on the ended one
// (LRM 9.6.2). So it is for a process ended deep in a chain of calls, for one
// whose block is its own, and where the disabling process is itself inside the
// block it disables.
module Top;
  process victim;
  int victim_ran_on = 0;
  int survivor_left_at = -1;
  int disabler_tail = 0;
  int disabler_left_at = -1;

  process own;
  int own_ran_on = 0;

  process again;
  int turns = 0;

  // `who` is 0 for the process killed, 1 for the one that kills it and then
  // disables the block it is in too, and 2 for a bystander.
  task automatic share(int who, int depth);
    begin : shared
      if (depth > 0) share(who, depth - 1);
      else if (who == 1) begin
        #1 victim.kill();
        disable shared;
      end else begin
        if (who == 0) victim = process::self();
        #100;
      end
      if (who == 0) victim_ran_on = 1;
      if (who == 1) disabler_tail = 1;
    end
    if (who == 0) victim_ran_on = 1;
    if (who == 1) disabler_left_at = $time;
    if (who == 2) survivor_left_at = $time;
  endtask

  initial share(0, 3);
  initial share(1, 2);
  initial share(2, 1);

  initial begin
    begin : mine
      own = process::self();
      #100;
      own_ran_on = 1;
    end
    own_ran_on = 1;
  end

  initial begin
    #2 own.kill();
    disable mine;
    disable mine;
  end

  final begin
    if (victim.status() != process::KILLED)
      $fatal(1, "the killed process was in state %0d", victim.status());
    if (victim_ran_on !== 0)
      $fatal(1, "victim_ran_on was %0d, expected 0", victim_ran_on);
    if (survivor_left_at !== 1)
      $fatal(1, "survivor_left_at was %0d, expected 1", survivor_left_at);
    if (disabler_tail !== 0)
      $fatal(1, "disabler_tail was %0d, expected 0", disabler_tail);
    if (disabler_left_at !== 1)
      $fatal(1, "disabler_left_at was %0d, expected 1", disabler_left_at);
    if (own.status() != process::KILLED)
      $fatal(1, "the process killed in its own block was in state %0d",
             own.status());
    if (own_ran_on !== 0)
      $fatal(1, "own_ran_on was %0d, expected 0", own_ran_on);
    $display("All checks passed");
  end
endmodule
