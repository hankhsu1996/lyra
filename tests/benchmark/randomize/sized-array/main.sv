// @measure: run
// @work: call
//
// Each call draws the size of a dynamic array and then its elements, whose
// constraints are stated once the size is known (LRM 18.5.7.1), so a call
// states what it asks more than once and makes the array anew.
module Top;
  class Payload;
    rand bit [7:0] data[];
    constraint legal {
      data.size() inside {[4:16]};
      foreach (data[i]) data[i] < 200;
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
      if (p.data[0] == 1 && p.data[1] == 1 && p.data[2] == 1 &&
          p.data[3] == 1)
        all_one++;
    end

    $display("sized-array done: drawn=%0d all_one=%0d", drawn, all_one);
    $finish;
  end
endmodule
