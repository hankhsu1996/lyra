// @measure: run
// @work: call
//
// Each call draws four fields of an object that no constraint reads, so what a
// call costs is everything `randomize()` does whatever it is asked: finding the
// variables, asking which of them it may choose, drawing and writing back.
module Top;
  class Transaction;
    rand bit [31:0] address;
    rand bit [7:0] length;
    rand bit [2:0] kind;
    rand bit write;
  endclass

  initial begin
    int num_calls;
    int drawn;
    int all_one;
    automatic Transaction t = new;

    if (!$value$plusargs("work=%d", num_calls)) num_calls = 1;

    drawn = 0;
    all_one = 0;
    for (int n = 0; n < num_calls; n++) begin
      if (t.randomize()) drawn++;
      if (t.address == 1 && t.length == 1 && t.kind == 1 && t.write) all_one++;
    end

    $display("free-fields done: drawn=%0d all_one=%0d", drawn, all_one);
    $finish;
  end
endmodule
