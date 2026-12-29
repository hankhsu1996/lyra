// A delay and a repeat count are expressions of a procedural statement, so each
// may include a blocking assignment in parentheses of its own, or an increment,
// which needs none (LRM 11.3.6, 11.4.2). The assignment is made once, as the
// delay or count is evaluated, and its value is how long the process waits or
// how many events it waits for (LRM 9.4.1, 9.4.5).
module Top;
  int length;
  int count;
  int source;
  int target;
  int scheduled;
  bit clock;
  bit done;

  initial begin
    source = 11;

    #((length = 3));
    if ($time !== 3) $fatal(1, "a delay of 3 ended at %0t", $time);
    if (length !== 3) $fatal(1, "the delay assigned %0d, expected 3", length);

    #(length++);
    if ($time !== 6) $fatal(1, "a delay of 3 after 3 ended at %0t", $time);
    if (length !== 4) $fatal(1, "the delay left %0d, expected 4", length);

    target = #((length = 2)) source;
    if ($time !== 8) $fatal(1, "a delay of 2 after 6 ended at %0t", $time);
    if (length !== 2) $fatal(1, "the delay assigned %0d, expected 2", length);
    if (target !== 11) $fatal(1, "the target was %0d, expected 11", target);

    target = 0;
    target = #(++length) source;
    if ($time !== 11) $fatal(1, "a delay of 3 after 8 ended at %0t", $time);
    if (length !== 3) $fatal(1, "the delay left %0d, expected 3", length);
    if (target !== 11) $fatal(1, "the target was %0d, expected 11", target);

    scheduled <= #((length = 5)) source;
    if ($time !== 11) $fatal(1, "a nonblocking assignment waited");
    if (length !== 5) $fatal(1, "the delay assigned %0d, expected 5", length);
    #4;
    if (scheduled !== 0) $fatal(1, "the update came before its delay");
    #2;
    if (scheduled !== 11)
      $fatal(1, "the target was %0d after its delay, expected 11", scheduled);

    // The clock rises at 20, 30 and 40.
    target = 0;
    target = repeat ((count = 2)) @(posedge clock) source;
    if ($time !== 30) $fatal(1, "two edges after 17 ended at %0t", $time);
    if (count !== 2) $fatal(1, "the count assigned %0d, expected 2", count);
    if (target !== 11) $fatal(1, "the target was %0d, expected 11", target);
    done = 1'b1;
  end

  initial begin
    #20 clock = 1'b1;
    #5 clock = 1'b0;
    #5 clock = 1'b1;
    #5 clock = 1'b0;
    #5 clock = 1'b1;
  end

  final begin
    if (!done) $fatal(1, "the process never finished");
    $display("All checks passed");
  end
endmodule
