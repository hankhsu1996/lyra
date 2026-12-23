// A hierarchical name is resolved in an instance of the module that writes it
// (LRM 23.6, 23.8). A module instantiated only in a generate block that is not
// itself instantiated has none (LRM 23.3.1, 27.5), so nothing says what type a
// coverpoint of such a name has, nor that the values a queue gives its bins do
// not suit it (LRM 19.5.1.2). The design is legal and runs.
module Source;
  bit [3:0] value;
endmodule

module Coverage(input logic clk);
  int values [$] = '{1, 3};
  covergroup sampled @(posedge clk);
    coverpoint source.value { bins listed[] = values; }
  endgroup
  sampled group = new;
endmodule

module Top;
  parameter bit COVERED = 0;
  logic clk = 0;

  if (COVERED) begin : covered
    Source source();
    Coverage coverage(clk);
  end

  initial begin
    #1 clk = 1;
    #1;
    $display("All checks passed");
    $finish;
  end
endmodule
