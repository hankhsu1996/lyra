interface Bus;
  int v;
  modport view(input .next(v + 1));
  initial @(v);
  initial @(view.next);  // refused: reaching 'next' from here is not yet supported
endinterface

module Top;
  Bus bus ();
endmodule
