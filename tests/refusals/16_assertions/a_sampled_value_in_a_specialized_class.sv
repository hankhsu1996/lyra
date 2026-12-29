package Shared;
  bit clk;
  int n;

  class Reader #(
      type T = int
  );
    T unused;
    task earlier(output int seen);
      seen = $past(n, 1, , @(posedge clk));  // refused: a sampled value function reading as of an earlier tick, in a method of a package's class specialized by a type an instance declares, is not yet supported
    endtask
  endclass
endpackage

module Top;
  class Local;
  endclass

  Shared::Reader #(int) of_a_shared_type = new;
  Shared::Reader #(Local) of_a_local_type = new;
  int seen;
  initial of_a_shared_type.earlier(seen);
  initial of_a_local_type.earlier(seen);
endmodule
