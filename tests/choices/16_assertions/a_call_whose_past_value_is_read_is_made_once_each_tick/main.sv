// The past value of a call is what it answered in the earlier time step (LRM
// 16.5.1, 16.9.3). The text does not say how often the function is called to
// answer that, or where in the step.
//
// Lyra calls once at each tick, however many ticks back the value is read and
// whether or not anything reads it. The call is made in the Observed region,
// where an assertion of the same step makes its calls, so it reads what a
// nonblocking assignment of the tick wrote. A read reaching further back than
// the ticks so far makes the call itself, for the default sampled value, so it
// answers with the variable as it is then, and nothing calls a function before
// the first tick. A call handed an automatic variable is made where the past
// value is read.
module Top;
  bit clk = 0;
  int level = 0;
  int ticks = 0;
  int calls = 0;
  int unread_calls = 0;
  int handed_calls = 0;

  function automatic int get();
    calls++;
    return level;
  endfunction
  function automatic int unread();
    unread_calls++;
    return level;
  endfunction
  function automatic int handed(int v);
    handed_calls++;
    return v;
  endfunction

  always #5 clk = !clk;

  always @(posedge clk) begin
    automatic int i = ticks;
    ticks++;
    level <= level + 1;
    // Tick n leaves `level` at n once its nonblocking assignments are made, and
    // the first two reads reach no tick, so each finds it as it is there.
    if ($past(get(), 2) !== (ticks > 2 ? ticks - 2 : ticks - 1))
      $fatal(1, "wrong two ticks back at tick %0d", ticks);
    if (ticks > 100 && $past(unread()) == 0) $fatal(1, "never reached");
    if (ticks == 2 && $past(handed(i)) !== 1) $fatal(1, "as of now");
  end

  // The assertion of a tick makes its own call beside what the tick before
  // left, and the variable moved by one between them. At the first tick both
  // calls are made there.
  int agreed = 0;
  function automatic int moved();
    return level;
  endfunction
  assert property (@(posedge clk)
                   moved() == $past(moved()) + (ticks == 0 ? 0 : 1)) agreed++;
  else $fatal(1, "the two calls are of different regions");

  initial begin
    #48;
    if (ticks != 5 || agreed != 5)
      $fatal(1, "%0d ticks, %0d agreed", ticks, agreed);
    if (calls != 5 + 2) $fatal(1, "%0d calls, expected 7", calls);
    if (unread_calls != 5)
      $fatal(1, "%0d unread calls, expected 5", unread_calls);
    if (handed_calls != 1)
      $fatal(1, "%0d calls over an automatic, expected 1", handed_calls);
    $display("All checks passed");
    $finish;
  end
endmodule
