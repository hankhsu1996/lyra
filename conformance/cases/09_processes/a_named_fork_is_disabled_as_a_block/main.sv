// A parallel block may be named as a sequential one is (LRM 9.3.4), and
// disabling it terminates the activity of the block with every activity enabled
// within it, going on with the statement after it (LRM 9.6.2). So its branches
// end where they stand, whether another process disables it, one of the
// branches does, or the process that started them does from past a `join_none`,
// and the process waiting at the `join` goes on at once. A block inside one
// branch is that branch's alone, so its disable leaves the other branches
// running and the join waiting for them.
module Top;
  int outside_tails = 0;
  int outside_after = -1;

  int branch_tails = 0;
  int branch_after = -1;
  int rounds = 0;

  int detached_tails = 0;
  int detached_after = -1;

  int inner_tails = 0;
  int inner_left_at = -1;
  int other_done_at = -1;
  int inner_after = -1;

  initial begin
    fork : outside
      begin
        #50;
        outside_tails++;
      end
      begin : with_a_name
        #60;
        outside_tails++;
      end
    join
    outside_after = $time;
  end
  initial #3 disable outside;

  initial begin
    repeat (3) begin
      fork : by_a_branch
        begin
          #50;
          branch_tails++;
        end
        begin
          #2;
          rounds++;
          disable by_a_branch;
          branch_tails++;
        end
      join
    end
    branch_after = $time;
  end

  initial begin
    fork : detached
      begin
        #50;
        detached_tails++;
      end
      begin
        #60;
        detached_tails++;
      end
    join_none
    #4;
    disable detached;
    wait fork;
    detached_after = $time;
  end

  initial begin
    fork : whole
      begin
        begin : part
          #50;
          inner_tails++;
        end
        inner_left_at = $time;
      end
      begin
        #20;
        other_done_at = $time;
      end
    join
    inner_after = $time;
  end
  initial #5 disable whole.part;

  final begin
    if (outside_tails !== 0)
      $fatal(1, "outside_tails was %0d, expected 0", outside_tails);
    if (outside_after !== 3)
      $fatal(1, "outside_after was %0d, expected 3", outside_after);
    if (rounds !== 3) $fatal(1, "rounds was %0d, expected 3", rounds);
    if (branch_tails !== 0)
      $fatal(1, "branch_tails was %0d, expected 0", branch_tails);
    if (branch_after !== 6)
      $fatal(1, "branch_after was %0d, expected 6", branch_after);
    if (detached_tails !== 0)
      $fatal(1, "detached_tails was %0d, expected 0", detached_tails);
    if (detached_after !== 4)
      $fatal(1, "detached_after was %0d, expected 4", detached_after);
    if (inner_tails !== 0)
      $fatal(1, "inner_tails was %0d, expected 0", inner_tails);
    if (inner_left_at !== 5)
      $fatal(1, "inner_left_at was %0d, expected 5", inner_left_at);
    if (other_done_at !== 20)
      $fatal(1, "other_done_at was %0d, expected 20", other_done_at);
    if (inner_after !== 20)
      $fatal(1, "inner_after was %0d, expected 20", inner_after);
    $display("All checks passed");
  end
endmodule
