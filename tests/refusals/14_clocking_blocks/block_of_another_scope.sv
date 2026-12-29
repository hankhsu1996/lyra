module OwnClock;
  if (1) begin : nested
    bit clk;
    logic value;
    clocking cb @(posedge clk);
      output value;
    endclocking
  end
  initial nested.cb.value <= 1;
endmodule

module OuterClock;
  bit clk;
  logic value;
  if (1) begin : nested
    clocking cb @(posedge clk);  // refused: a clocking event reading 'clk', which the scope declaring the block does not declare, is not yet supported
      output value;
    endclocking
  end
  initial nested.cb.value <= 1;
endmodule

module Top;
  OwnClock own_clock ();
  OuterClock outer_clock ();
endmodule
