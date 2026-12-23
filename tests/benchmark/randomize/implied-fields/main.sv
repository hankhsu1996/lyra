// @measure: run
// @work: call
//
// Each call draws the fields of a bus transaction whose constraints tie them
// together: the kind of transfer says how its address is aligned, and a write
// is short. A field can then not be drawn by itself, which is what this costs
// past a case whose fields are each held to values of their own.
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
      kind == 1 -> address[0] == 0;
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
      if (t.address == 1 && t.length == 1 && t.kind == 3 && t.write) all_one++;
    end

    $display("implied-fields done: drawn=%0d all_one=%0d", drawn, all_one);
    $finish;
  end
endmodule
