// @measure: run
// @work: call
//
// Each call draws an array whose first element is bounded by a value of the
// object that no other call finds there, each next element one more than the
// one before it, and beside it an array of flags each raised once the one before
// it is. No two calls draw from one condition, so what a call costs is working
// out what a chain of constraints leaves to choose.
module Top;
  class Burst;
    int highest;
    rand bit [15:0] address[32];
    rand bit [3:0] stage[64];
    constraint consecutive {
      address[0] < highest;
      foreach (address[i]) if (i > 0) address[i] == address[i-1] + 1;
    }
    constraint raised {
      stage[0] == 1;
      foreach (stage[i]) if (i > 0) (stage[i-1] == 1) -> (stage[i] == 1);
    }
  endclass

  initial begin
    int num_calls;
    int drawn;
    int chained;
    automatic Burst b = new;

    if (!$value$plusargs("work=%d", num_calls)) num_calls = 1;

    drawn = 0;
    chained = 0;
    for (int n = 0; n < num_calls; n++) begin
      b.highest = 1000 + n;
      if (b.randomize()) drawn++;
      if (b.address[31] == b.address[0] + 31 && b.stage[63] == 1) chained++;
    end

    $display("chained-array done: drawn=%0d chained=%0d", drawn, chained);
    $finish;
  end
endmodule
