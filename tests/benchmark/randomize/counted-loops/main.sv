// @measure: run
// @work: call
//
// Each call draws two loops whose steps divide how far they go, one of them at
// most a length that differs from call to call, so what a call costs is counting
// over small ranges of wide variables tied by a remainder.
module Top;
  class Loops;
    rand int first[2], step[2], last[2];
    int longest;
    constraint counted {
      foreach (step[i]) {
        first[i] inside {[-10:10]};
        step[i] inside {[-10:10]};
        last[i] inside {[-20:20]};
        (last[i] - first[i]) % step[i] == 0;
        if (first[i] < last[i]) step[i] > 0;
        else step[i] < 0;
      }
      last[0] - first[0] <= longest;
    }
  endclass

  initial begin
    int num_calls;
    int drawn;
    int still;
    automatic Loops l = new;

    if (!$value$plusargs("work=%d", num_calls)) num_calls = 1;

    drawn = 0;
    still = 0;
    for (int n = 0; n < num_calls; n++) begin
      l.longest = n % 25;
      if (l.randomize()) drawn++;
      if (l.first[0] == l.last[0]) still++;
    end

    $display("counted-loops done: drawn=%0d still=%0d", drawn, still);
    $finish;
  end
endmodule
