module Top;
  bit clk;
  event happened[2];

  assert property (@(posedge clk) !$past(happened[1].triggered));
  initial begin
    automatic int i = 1;
    $display($past(happened[i].triggered, 1, , @(posedge clk)));  // refused: a past value of 'triggered' on an event chosen by an automatic variable, a constant cast or a virtual interface is not yet supported
  end
endmodule
