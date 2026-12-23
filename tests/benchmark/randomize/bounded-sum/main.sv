// @measure: run
// @work: call
//
// Each call draws an address and a length of 32 bits whose sum stays within a
// memory, so what a call costs is drawing evenly from a condition that carries
// through every bit of both.
module Top;
  class Region;
    rand bit [31:0] base;
    rand bit [31:0] length;
    constraint legal {
      base + length <= 32'h8000_0000;
      length inside {[1:4096]};
      base[1:0] == 0;
    }
  endclass

  initial begin
    int num_calls;
    int drawn;
    int all_one;
    automatic Region r = new;

    if (!$value$plusargs("work=%d", num_calls)) num_calls = 1;

    drawn = 0;
    all_one = 0;
    for (int n = 0; n < num_calls; n++) begin
      if (r.randomize()) drawn++;
      if (r.base == 4 && r.length == 1) all_one++;
    end

    $display("bounded-sum done: drawn=%0d all_one=%0d", drawn, all_one);
    $finish;
  end
endmodule
