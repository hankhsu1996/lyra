interface Bus;
  bit clk;
  logic [3:0] v, w;
  modport view(input clk, v, input .next(v + 1), output .both({v, w}));
endinterface

module Child (
    Bus.view bus
);
  initial $display(bus.next);
  assert property (@(posedge bus.clk) bus.v == 0);
  assert property (@(posedge bus.clk) bus.both == 0);
  assert property (@(posedge bus.clk) bus.next == 1);  // refused: a sampled value of a modport 'input' whose expression computes a value is not yet supported
  initial $display($past(bus.next, 1, , @(posedge bus.clk)));  // refused: a sampled value of a modport 'input' whose expression computes a value is not yet supported
endmodule

module Top;
  Bus bus ();
  Child child (bus);
endmodule
