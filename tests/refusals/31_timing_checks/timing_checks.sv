module Child (
    input d,
    input clk
);
  specify
    $setup(d, posedge clk, 3);  // refused: the timing check '$setup' is not yet supported
  endspecify
endmodule

module Top;
  reg d, clk;
  Child child (d, clk);
endmodule
