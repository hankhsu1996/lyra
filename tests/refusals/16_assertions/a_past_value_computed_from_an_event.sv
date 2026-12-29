interface Bus;
  event go;
  event each[2];
  modport view(input .fired(go.triggered), input .first(each[0].triggered));
endinterface

module Reader (
    Bus.view port,
    input bit clk
);
  assert property (@(posedge clk) !$sampled(port.fired));
  assert property (@(posedge clk) !$past(port.fired));  // refused: a past value of a modport 'input' whose expression reads 'triggered' is not yet supported
endmodule

module Top;
  bit clk;
  Bus bus ();
  Reader reader (bus, clk);
  virtual Bus.view held = bus;

  always @(posedge clk) begin
    $display($sampled(held.first));
    $display($past(held.first));  // refused: a past value of a modport 'input' whose expression reads 'triggered' is not yet supported
  end
endmodule
