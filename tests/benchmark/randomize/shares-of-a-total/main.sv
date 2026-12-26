// @measure: run
// @work: call
//
// Each call shares a total among twenty counts, a different total from call to
// call, and gives ten registers names that all differ, so what a call costs is
// counting the ways to share, which no two calls ask alike, without trying any.
module Top;
  class Program;
    rand int count[20];
    rand bit [4:0] register[10];
    int total;
    constraint legal {
      foreach (count[i]) count[i] inside {[10:10000]};
      count.sum() == total;
      unique {register};
    }
  endclass

  initial begin
    int num_calls;
    int drawn;
    int even;
    automatic Program p = new;

    if (!$value$plusargs("work=%d", num_calls)) num_calls = 1;

    drawn = 0;
    even = 0;
    for (int n = 0; n < num_calls; n++) begin
      p.total = 10000 + n;
      if (p.randomize()) drawn++;
      if (p.count[0] == 500 && p.register[0] == 0) even++;
    end

    $display("shares-of-a-total done: drawn=%0d even=%0d", drawn, even);
    $finish;
  end
endmodule
