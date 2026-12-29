interface Bus;
  modport nothing(input .p());
endinterface

module Child (
    Bus.nothing nothing
);
  initial $display(nothing.p);  // refused: a modport port connected to nothing inside its interface is not yet supported
endmodule

module Top;
  Bus bus ();
  Child child (bus);
endmodule
