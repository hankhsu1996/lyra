// @measure: run
// @work: call
//
// Each call draws the fields of a bus transaction of which two are weighed by
// a distribution (LRM 18.5.3), whose item, once drawn, must be known to be
// possible before it is taken, so what this costs past the same fields with no
// distribution is asking that.
module Top;
  class Transaction;
    rand bit [31:0] address;
    rand bit [7:0] length;
    rand bit [2:0] kind;
    rand bit write;
    constraint legal {
      length dist {1 := 5, [2:16] :/ 3, [17:64] :/ 1};
      address < 32'h1000_0000;
      kind dist {0 := 1, 1 := 2, 2 := 7};
      kind == 2 -> address[1:0] == 0;
      write -> length <= 16;
    }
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

    $display("weighted-fields done: drawn=%0d all_one=%0d", drawn, all_one);
    $finish;
  end
endmodule
