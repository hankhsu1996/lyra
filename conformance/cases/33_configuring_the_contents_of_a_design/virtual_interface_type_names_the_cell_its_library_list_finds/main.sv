// @top: cfg
//
// Under a configuration, the library list it selects for a scope is the order
// in which an instance there searches for its cell (LRM 33.4.1.5), in place of
// the order the library map gives (LRM 33.8). A virtual interface type written
// in that scope names the cell that order finds, so the instance beside it is
// of its type and can be assigned to it (LRM 25.9): in a module body, in a
// class declared there, through a typedef, and inside an instance whose list an
// instance rule sets the other way.
module Holder;
  Inner n ();
  virtual Inner v;
  int width = 0;

  initial begin
    v = n;
    v.data = 1'b1;
    width = $bits(v.data);
  end
endmodule

module Top;
  Inner n ();
  virtual Inner v;
  typedef virtual Inner inner_vi;
  inner_vi named;
  Holder h ();

  class Probe;
    virtual Inner held;
    function int width();
      return $bits(held.data);
    endfunction
  endclass

  Probe p;
  int width = 0;
  int named_width = 0;
  int class_width = 0;

  initial begin
    p = new;
    v = n;
    v.data = 2'b10;
    width = $bits(v.data);
    named = n;
    named_width = $bits(named.data);
    p.held = n;
    class_width = p.width();
  end

  final begin
    if (width !== 2) $fatal(1, "the handle in Top named %0d bits, expected lib2's 2", width);
    if (n.data !== 2'b10) $fatal(1, "n.data was %b, expected 10", n.data);
    if (named_width !== 2) $fatal(1, "the typedef named %0d bits, expected lib2's 2", named_width);
    if (class_width !== 2) $fatal(1, "the class member named %0d bits, expected lib2's 2", class_width);
    if (h.width !== 1) $fatal(1, "the handle in h named %0d bits, expected lib1's 1", h.width);
    if (h.n.data !== 1'b1) $fatal(1, "h.n.data was %b, expected 1", h.n.data);
    $display("All checks passed");
  end
endmodule

config cfg;
  design work.Top;
  default liblist work lib2 lib1;
  instance Top.h liblist work lib1 lib2;
endconfig
