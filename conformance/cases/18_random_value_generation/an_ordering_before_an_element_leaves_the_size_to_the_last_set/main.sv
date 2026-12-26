// "Variables that are not explicitly ordered shall be solved with the last set
// of ordered variables" (LRM 18.5.9), and an array's size is such a variable
// (LRM 18.4). So where a variable is ordered before an element of an array
// whose size no ordering names, the variable is chosen first, each of its
// values as likely as another where some assignment completes it, and the size
// with the element or on the way to it, never ahead of what the element is
// ordered after. Over 2000 calls a value chosen with probability one quarter
// falls within 400 and 600 in all but a negligible share of runs.
module Top;
  class Transfer;
    rand bit [1:0] kind;
    rand bit [3:0] data[];
    constraint c {
      data.size() inside {[1:4]};
      kind == 0 -> data.size() == 1;
      kind == 0 -> data[0] == 5;
    }
    constraint o { solve kind before data[0]; }
  endclass

  initial begin
    static Transfer transfer = new;
    int zeros;
    for (int n = 0; n < 2000; n++) begin
      if (transfer.randomize() !== 1) $fatal(1, "an ordering failed the call");
      if (transfer.kind == 0) begin
        zeros++;
        if (transfer.data.size() !== 1 || transfer.data[0] !== 5)
          $fatal(1, "kind 0 left %p", transfer.data);
      end
    end
    if (zeros < 400 || zeros > 600)
      $fatal(1, "a value ordered before an element was taken in %0d of 2000 calls", zeros);
    $display("All checks passed");
  end
endmodule
