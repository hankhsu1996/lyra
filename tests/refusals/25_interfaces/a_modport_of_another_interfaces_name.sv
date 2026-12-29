interface Inner;
  logic v;
endinterface

interface Bus (
    Inner inner
);
  logic v;
  modport own(output .p(v));
  modport beneath(output .p(inner.v));  // refused: a modport naming 'v', which its interface does not declare where the modport is, is not yet supported
endinterface

module Top;
  Inner inner ();
  Bus bus (inner);
endmodule
