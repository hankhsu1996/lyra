// @measure: run
// @work: call
//
// Each call adds constraints of its own (LRM 18.7) to an object's, one of
// which reads a variable of the test that no two calls find the same, beside a
// soft constraint kept wherever it can be (LRM 18.5.13). What is asked of the
// address is then another condition every call, so what was worked out for it in
// one serves no other.
module Top;
  class Transaction;
    rand bit [31:0] address;
    rand bit [7:0] length;
    rand bit [2:0] kind;
    rand bit write;
    constraint legal {
      length inside {[1:64]};
      address < 32'h1000_0000;
      kind <= 3;
      kind == 2 -> address[1:0] == 0;
      soft write == 0;
    }
  endclass

  initial begin
    int num_calls;
    int drawn;
    int written;
    bit [15:0] page;
    automatic Transaction t = new;

    if (!$value$plusargs("work=%d", num_calls)) num_calls = 1;

    drawn = 0;
    written = 0;
    for (int n = 0; n < num_calls; n++) begin
      page = 16'(n);
      if (t.randomize() with {
            length < 9;
            address[27:12] == page;
          })
        drawn++;
      if (t.write) written++;
    end

    $display("inline-and-soft done: drawn=%0d written=%0d", drawn, written);
    $finish;
  end
endmodule
