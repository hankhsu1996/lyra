interface Bus;
  extern forkjoin task by_value(input int v);
  extern forkjoin task by_reference(ref int v);  // refused: a 'ref' formal of an 'extern forkjoin' task is not yet supported
endinterface

module Child (
    Bus bus
);
  task automatic bus.by_value(input int v);
  endtask
  task automatic bus.by_reference(ref int v);
    v = 1;
  endtask
endmodule

module Top;
  Bus bus ();
  Child first (bus), second (bus);
  int v;
  initial bus.by_value(v);
  initial bus.by_reference(v);
endmodule
