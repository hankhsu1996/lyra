// A task is enabled from a statement (LRM 13.3), and the grammar of a for-loop's
// step names a function's call, which is written as any subroutine call is (LRM
// A.6.8, A.8.2). Lyra runs a task enabled there as it runs one enabled by a
// statement at the end of the loop's body, where a continue lands: it may take
// time, and the next pass starts once it has returned.
module Top;
  int passes;
  int last;
  time ended;
  string trace;

  task automatic wait_for(int amount, output int waited);
    #(amount);
    waited = amount;
  endtask

  task automatic settle();
    #1 trace = {trace, "s"};
  endtask

  initial begin
    trace = "";
    for (int i = 1; i <= 3; wait_for(i * 10, last), settle(), i++) begin
      passes++;
      if (i == 2) continue;
      trace = {trace, "b"};
    end
    ended = $time;
  end

  final begin
    if (passes !== 3) $fatal(1, "passes was %0d, expected 3", passes);
    if (last !== 30) $fatal(1, "last was %0d, expected 30", last);
    if (ended !== 63) $fatal(1, "ended was %0t, expected 63", ended);
    if (trace != "bssbs") $fatal(1, "trace was %s, expected bssbs", trace);
    $display("All checks passed");
  end
endmodule
