// Disabling a block inside an automatic task proceeds as for a regular task,
// for all concurrent executions of the task (LRM 9.6.2). So a call down a chain
// of calls, each inside its own execution of the block, that disables the block
// ends the chain up to the outermost execution, which goes on with the
// statement after the block, whether the task disabled it from inside the block
// or another process did. An inner block disabled from an execution further in
// ends the same way, and a block around it that is not disabled goes on. A
// block several branches of a fork execute at once is left by each branch. The
// same holds of a task of a package and of a class, whose block is one for the
// whole program and for the whole class.
package P;
  int left_at[2] = '{-1, -1};

  task automatic hold(int which);
    begin : held
      if (which == 1) fork #3 disable held; join_none
      #50;
    end
    left_at[which] = $time;
  endtask
endpackage

class Holder;
  int left_at = -1;

  task hold(bit ends_it);
    begin : held
      if (ends_it) fork #4 disable held; join_none
      #50;
    end
    left_at = $time;
  endtask
endclass

module Top;
  Holder holders[2];
  initial begin
    foreach (holders[i]) holders[i] = new;
    fork
      P::hold(0);
      P::hold(1);
      holders[0].hold(0);
      holders[1].hold(1);
    join
  end

  int task_tails = 0;
  int task_landings = 0;
  int task_resumed_at = -1;

  int away_tails = 0;
  int away_landings = 0;
  int away_resumed_at = -1;

  int inner_landings = 0;
  int outer_goes_on = 0;

  int branch_tails = 0;
  int branches_left = 0;
  int branches_left_at = -1;

  task automatic reenter(int depth);
    begin : level
      #1;
      if (depth == 0) disable level;
      reenter(depth - 1);
      task_tails++;
    end
    task_landings++;
  endtask

  task automatic wait_deep(int depth);
    begin : held
      if (depth == 0) #100;
      else wait_deep(depth - 1);
      away_tails++;
    end
    away_landings++;
  endtask

  task automatic two_blocks(int depth);
    begin : around
      begin : within_it
        if (depth == 0) disable within_it;
        two_blocks(depth - 1);
        task_tails++;
      end
      inner_landings++;
      outer_goes_on = depth;
    end
  endtask

  initial begin
    two_blocks(2);
    reenter(3);
    task_resumed_at = $time;
  end

  initial begin
    wait_deep(3);
    away_resumed_at = $time;
  end

  initial begin
    repeat (3) begin
      fork
        begin
          begin : shared
            #10;
            branch_tails++;
          end
          branches_left++;
        end
      join_none
    end
    wait fork;
    branches_left_at = $time;
  end

  initial #7 disable shared;
  initial #6 disable wait_deep.held;

  final begin
    if (task_tails !== 0) $fatal(1, "task_tails was %0d, expected 0", task_tails);
    if (task_landings !== 1)
      $fatal(1, "task_landings was %0d, expected 1", task_landings);
    if (task_resumed_at !== 4)
      $fatal(1, "task_resumed_at was %0d, expected 4", task_resumed_at);
    if (away_tails !== 0) $fatal(1, "away_tails was %0d, expected 0", away_tails);
    if (away_landings !== 1)
      $fatal(1, "away_landings was %0d, expected 1", away_landings);
    if (away_resumed_at !== 6)
      $fatal(1, "away_resumed_at was %0d, expected 6", away_resumed_at);
    if (inner_landings !== 1)
      $fatal(1, "inner_landings was %0d, expected 1", inner_landings);
    if (outer_goes_on !== 2)
      $fatal(1, "outer_goes_on was %0d, expected 2", outer_goes_on);
    if (branch_tails !== 0)
      $fatal(1, "branch_tails was %0d, expected 0", branch_tails);
    if (branches_left !== 3)
      $fatal(1, "branches_left was %0d, expected 3", branches_left);
    if (branches_left_at !== 7)
      $fatal(1, "branches_left_at was %0d, expected 7", branches_left_at);
    foreach (P::left_at[i])
      if (P::left_at[i] !== 3)
        $fatal(1, "P::left_at[%0d] was %0d, expected 3", i, P::left_at[i]);
    foreach (holders[i])
      if (holders[i].left_at !== 4)
        $fatal(1, "holders[%0d] left at %0d, expected 4", i, holders[i].left_at);
    $display("All checks passed");
  end
endmodule
