interface Bus (
    input bit clk
);
  bit v;
  sequence seen;
    @(posedge clk) v;
  endsequence
endinterface

module Top;
  bit clk, a;
  int v;
  event happened;
  Bus bus (clk);
  virtual Bus handle = bus;

  sequence matched;
    @(posedge clk) a;
  endsequence

  initial #1 v = #1 3;
  initial #1step v = 1;  // refused: a delay of '#1step' in a procedure is not yet supported
  initial v = #1step 3;  // refused: a delay of '#1step' in a procedure is not yet supported
  initial @(posedge clk);
  initial @* v = a;
  initial v = @(a) 3;
  initial v = @* a;  // refused: '@*' inside an assignment or an event trigger is not yet supported
  initial v = repeat (2) @* a;  // refused: '@*' inside an assignment or an event trigger is not yet supported
  initial ->> @* happened;  // refused: '@*' inside an assignment or an event trigger is not yet supported
  initial @(null);  // refused: an event control on a value of this type is not yet supported
  initial @(matched);  // refused: a sequence used as an event, or its 'triggered' or 'matched' method, is not yet supported
  initial @(handle.seen);  // refused: a sequence used as an event, or its 'triggered' or 'matched' method, is not yet supported
  initial wait (matched.triggered);  // refused: a sequence used as an event, or its 'triggered' or 'matched' method, is not yet supported
endmodule
