interface Inner;
  bit clk;
  logic v;
  function int answer();
    return 3;
  endfunction
  clocking cb @(posedge clk);
    inout v;
  endclocking
  modport view(input .p(v));
endinterface

interface Outer (
    Inner inner
);
endinterface

module Leaf (
    Inner inner
);
endmodule

module Child (
    Outer outer,
    Inner direct
);
  Leaf of_a_port (direct);
  Leaf of_its_port (outer.inner);  // refused: reaching 'inner' from here is not yet supported
  initial $display(direct.v, direct.answer());
  initial $display(outer.inner.v);  // refused: reaching 'v' from here is not yet supported
  initial $display(outer.inner.answer());  // refused: reaching 'answer' from here is not yet supported
  initial @(outer.inner.cb);  // refused: reaching 'cb' from here is not yet supported
  initial outer.inner.cb.v <= 1;  // refused: reaching 'cb' from here is not yet supported
  initial @(outer.inner.view.p);  // refused: reaching 'p' from here is not yet supported
endmodule

module Top;
  Inner inner ();
  Outer outer (inner);
  Child child (outer, inner);
endmodule
