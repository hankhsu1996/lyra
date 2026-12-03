// @reports-none: error finish
//
// `$finish` ends the simulation (LRM 20.2), and the standard does not say
// what becomes of the events its time slot still holds. Lyra performs the
// nonblocking updates the slot holds, and runs no process they wake: a
// process waiting on the updated variable stays where it waits.
module Top;
  int x = 0;
  int woke = 0;

  always @(x) woke = 1;

  initial begin
    #1;
    x <= 1;
    $finish(0);
  end

  final begin
    if (x !== 1) $fatal(1, "x was %0d, expected the update to land", x);
    if (woke !== 0) $fatal(1, "a process woken after $finish ran");
    $display("All checks passed");
  end
endmodule
