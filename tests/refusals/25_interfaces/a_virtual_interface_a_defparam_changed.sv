// options: --compat all
interface Inner;
  parameter int kCount = 1;
  int list[kCount];
endinterface

interface Outer;
  int v;
  Inner inner ();
endinterface

module Top;
  Outer as_declared ();
  Outer changed ();
  defparam changed.inner.kCount = 3;
  virtual Outer first = as_declared;
  virtual Outer second = changed;  // refused: an interface instance whose hierarchy a defparam, a bind or a configuration changed, as a virtual interface's value, is not yet supported
endmodule
