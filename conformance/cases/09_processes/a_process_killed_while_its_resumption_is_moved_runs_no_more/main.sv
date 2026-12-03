// Two processes resumed by a zero delay are two Inactive events, moved into
// the Active region together (LRM 4.5). Whichever runs first kills the other,
// which is then terminated before it runs (LRM 9.7), so exactly one of them
// gets past its delay, whatever order the two run in (LRM 4.7).
module Top;
  process a;
  process b;
  int ran;

  initial begin
    a = process::self();
    #1;
    #0;
    b.kill();
    ran++;
  end

  initial begin
    b = process::self();
    #1;
    #0;
    a.kill();
    ran++;
  end

  final begin
    if (ran !== 1)
      $fatal(1, "%0d processes ran past the delay, expected 1", ran);
    if ((a.status() == process::KILLED) == (b.status() == process::KILLED))
      $fatal(1, "statuses were %0d and %0d, expected one KILLED", a.status(),
             b.status());
    $display("All checks passed");
  end
endmodule
