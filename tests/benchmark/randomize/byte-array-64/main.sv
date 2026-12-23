// @measure: run
// @work: call
//
// Each call draws an array of 64 bytes, each held to a range by a `foreach`
// (LRM 18.5.7.1): four times the elements of the array of 16 beside it, none
// of which bears on another, so what a call costs past four times that one's
// is what grows faster than the array.
module Top;
  localparam int COUNT = 64;

  class Payload;
    rand bit [7:0] data[COUNT];
    constraint legal {
      foreach (data[i]) data[i] inside {[1:200]};
    }
  endclass

  initial begin
    int num_calls;
    int drawn;
    int all_one;
    automatic Payload p = new;

    if (!$value$plusargs("work=%d", num_calls)) num_calls = 1;

    drawn = 0;
    all_one = 0;
    for (int n = 0; n < num_calls; n++) begin
      if (p.randomize()) drawn++;
      if (p.data[0] == 1 && p.data[5] == 1 && p.data[10] == 1 &&
          p.data[COUNT-1] == 1)
        all_one++;
    end

    $display("byte-array-64 done: drawn=%0d all_one=%0d", drawn, all_one);
    $finish;
  end
endmodule
