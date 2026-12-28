// A disable statement applied to a named block that is not being executed has
// no effect (LRM 9.6.2). A block is executed no more once the process has left
// it, whether at its end or by a `break`, a `continue` or a `return` (LRM
// 12.8), so a disable of it, or of a block it was nested in, reaches nothing of
// a process that has jumped out of both and is waiting past them. A block still
// around the place the process jumped to is being executed all the same, and
// its disable ends it.
module Top;
  int after_break = -1;
  int after_continue = -1;
  int after_return = -1;
  int after_end = -1;
  int still_inside = 9;
  int resumed_past_holder = -1;
  int passes;
  int tails = 0;

  task automatic returns_from_two_deep();
    begin : ret_outer
      begin : ret_inner
        if (passes >= 0) return;
        tails++;
      end
      tails++;
    end
  endtask

  initial begin
    repeat (3) begin : brk_outer
      begin : brk_inner
        break;
        tails++;
      end
      tails++;
    end
    #10;
    after_break = $time;
  end

  initial begin
    passes = 0;
    repeat (3) begin : cnt_outer
      begin : cnt_inner
        passes++;
        continue;
        tails++;
      end
      tails++;
    end
    #10;
    after_continue = $time;
  end

  initial begin
    begin : end_outer
      begin : end_inner
        #1;
      end
      #1;
    end
    #10;
    after_end = $time;
  end

  initial begin
    returns_from_two_deep();
    #10;
    after_return = $time;
  end

  initial begin
    still_inside = 0;
    begin : holder
      repeat (3) begin : held_outer
        begin : held_inner
          break;
        end
      end
      #10;
      still_inside = 1;
    end
    resumed_past_holder = $time;
  end

  initial begin
    #5;
    disable brk_outer.brk_inner;
    disable brk_outer;
    disable cnt_outer.cnt_inner;
    disable cnt_outer;
    disable end_outer.end_inner;
    disable end_outer;
    disable returns_from_two_deep.ret_outer.ret_inner;
    disable returns_from_two_deep.ret_outer;
    disable returns_from_two_deep;
    disable holder.held_outer.held_inner;
    disable holder.held_outer;
    disable holder;
  end

  final begin
    if (tails !== 0)
      $fatal(1, "%0d statements past a jump ran, expected 0", tails);
    if (passes !== 3) $fatal(1, "passes was %0d, expected 3", passes);
    if (after_break !== 10)
      $fatal(1, "after_break was %0d, expected 10", after_break);
    if (after_continue !== 10)
      $fatal(1, "after_continue was %0d, expected 10", after_continue);
    if (after_end !== 12) $fatal(1, "after_end was %0d, expected 12", after_end);
    if (after_return !== 10)
      $fatal(1, "after_return was %0d, expected 10", after_return);
    if (still_inside !== 0)
      $fatal(1, "still_inside was %0d, expected 0", still_inside);
    if (resumed_past_holder !== 5)
      $fatal(1, "resumed_past_holder was %0d, expected 5", resumed_past_holder);
    $display("All checks passed");
  end
endmodule
