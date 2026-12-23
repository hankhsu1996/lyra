// Whether an open array's scalar or packed elements have addresses is the
// tool's to say (LRM Annex H.12.3, H.12.4), since a tool may keep them in a
// form of its own. Lyra holds every element as an individual value of its type
// crosses, a scalar as an svBit or an svLogic and a packed value as its
// canonical groups, so each has an address and the array is one C array of
// them. This case holds Lyra to that, for an element whose packed width the
// actual supplies too.
module Top;
  typedef enum bit {OFF, ON} switch_t;
  typedef enum logic [3:0] {FOUR = 4, NINE = 9} digit_t;

  import "DPI-C" function int bits(inout bit a[]);
  import "DPI-C" function int logics(inout logic a[]);
  import "DPI-C" function int switches(inout switch_t a[]);
  import "DPI-C" function int narrow(inout bit [7:0] a[]);
  import "DPI-C" function int digits(inout digit_t a[]);
  import "DPI-C" function int integers(inout integer a[]);
  import "DPI-C" function int any_width(inout bit [] a[]);

  bit b[2] = '{1'b1, 1'b0};
  logic l[2] = '{1'bz, 1'bx};
  switch_t s[2] = '{ON, OFF};
  bit [7:0] n[2] = '{8'h12, 8'h34};
  digit_t d[2] = '{FOUR, NINE};
  integer i[2] = '{5, 32'bx};
  int w[2] = '{7, -8};

  initial begin
    // The foreign side exchanges the two elements where they lie.
    if (bits(b) !== 1) $fatal(1, "a bit is no svBit");
    if (logics(l) !== 1) $fatal(1, "a logic is no svLogic");
    if (switches(s) !== 1) $fatal(1, "an enumeration of bit is no svBit");
    if (narrow(n) !== 1) $fatal(1, "a bit [7:0] is no svBitVecVal");
    if (digits(d) !== 1) $fatal(1, "an enumeration of logic [3:0] is no svLogicVecVal");
    if (integers(i) !== 1) $fatal(1, "an integer is no svLogicVecVal");
    if (any_width(w) !== 1) $fatal(1, "a bit [] is no svBitVecVal");

    if (b[0] !== 1'b0 || b[1] !== 1'b1) $fatal(1, "b is %p", b);
    if (l[0] !== 1'bx || l[1] !== 1'bz) $fatal(1, "l is %p", l);
    if (s[0] !== OFF || s[1] !== ON) $fatal(1, "s is %p", s);
    if (n[0] !== 8'h34 || n[1] !== 8'h12) $fatal(1, "n is %p", n);
    if (d[0] !== NINE || d[1] !== FOUR) $fatal(1, "d is %p", d);
    if (i[0] !== 32'bx || i[1] !== 5) $fatal(1, "i is %p", i);
    if (w[0] !== -8 || w[1] !== 7) $fatal(1, "w is %p", w);
    $display("All checks passed");
  end
endmodule
