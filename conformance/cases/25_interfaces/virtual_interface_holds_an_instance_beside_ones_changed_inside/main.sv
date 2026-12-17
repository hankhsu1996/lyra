// A defparam declared outside an interface that reaches into one instance's
// hierarchy makes only that instance illegal to assign to a virtual interface
// (LRM 25.9), and a bind directive adds an instance inside the one instance it
// names (LRM 23.11). Another instance of the same interface stays an interface
// instance of the virtual interface's type, so it can be assigned and reached
// through the handle, while the overridden one keeps the parameter the
// defparam gave the instance inside it (LRM 23.10.1) and the bound one holds
// the instance bound into it.
interface Inner #(
    parameter int W = 1
);
  logic [W-1:0] data;

  function automatic int Width();
    return $bits(data);
  endfunction
endinterface

interface Outer;
  Inner n ();
  int tag;

  function automatic int Width();
    return n.Width();
  endfunction
endinterface

module Top;
  Outer b ();
  Outer c ();
  Outer a ();
  virtual Outer v;

  defparam b.n.W = 4;
  bind Top.c Inner extra ();

  int width_through_handle = 0;

  initial begin
    v = a;
    v.tag = 10;
    v.n.data = 1'b1;
    width_through_handle = v.Width();
    b.n.data = 4'hf;
    c.extra.data = 1'b1;
  end

  final begin
    if (width_through_handle !== 1) $fatal(1, "the handle reported width %0d, expected 1", width_through_handle);
    if (a.tag !== 10) $fatal(1, "a.tag was %0d, expected 10", a.tag);
    if (a.n.data !== 1'b1) $fatal(1, "a.n.data was %b, expected 1", a.n.data);
    if (b.Width() !== 4) $fatal(1, "b reported width %0d, expected 4", b.Width());
    if (b.n.data !== 4'hf) $fatal(1, "b.n.data was %h, expected f", b.n.data);
    if (c.extra.data !== 1'b1) $fatal(1, "c.extra.data was %b, expected 1", c.extra.data);
    $display("All checks passed");
  end
endmodule
