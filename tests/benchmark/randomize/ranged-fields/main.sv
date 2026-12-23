// @measure: run
// @work: call
//
// Each call draws four fields, three of them held to values of their own by a
// constraint reading that field alone, so what a call costs past one with no
// constraint is stating a few small conditions and drawing from each.
module Top;
  class Transaction;
    rand bit [31:0] address;
    rand bit [7:0] length;
    rand bit [2:0] kind;
    rand bit write;
    constraint legal {
      length inside {[1:64]};
      address < 32'h1000_0000;
      kind != 7;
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

    $display("ranged-fields done: drawn=%0d all_one=%0d", drawn, all_one);
    $finish;
  end
endmodule
