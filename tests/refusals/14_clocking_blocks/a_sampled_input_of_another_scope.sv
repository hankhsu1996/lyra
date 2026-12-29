module Child (
    input bit clk
);
  logic value, stepped;
  clocking cb @(posedge clk);
    input #2 value;
    input stepped;
  endclocking
endmodule

module Top;
  bit clk;
  Child child (clk);
  assert property (@(posedge clk) child.cb.stepped);
  assert property (@(posedge clk) child.cb.value);  // refused: a sampled value of an input of a clocking block another scope declares is not yet supported unless the input samples by #1step a variable or net that scope declares
endmodule
