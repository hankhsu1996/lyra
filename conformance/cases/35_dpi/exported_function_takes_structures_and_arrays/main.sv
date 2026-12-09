// An exported function's formals cross by the rules an imported one's do, and
// an unpacked structure or a fixed-size unpacked array is among the types it
// may take (LRM 35.5.6, Annex H.8.2): a structure as its C structure (H.7.8)
// and an array as a C array in natural order (H.7.3), each by a pointer the
// foreign caller allocates (H.8.4, H.8.5), so an output or inout one is the
// caller's storage written once the function returns.
module Top;
  typedef struct {
    byte b;
    int i;
    real r;
    bit [39:0] wide;
    string name;
  } item_t;

  import "DPI-C" context function int drive();

  export "DPI-C" function weigh_item;
  export "DPI-C" function fill_item;
  export "DPI-C" function grow_item;
  export "DPI-C" function weigh_ints;
  export "DPI-C" function scale_reals;
  export "DPI-C" function name_all;

  function int weigh_item(input item_t t);
    return t.b + (2 * t.i) + int'(3 * t.r) + (4 * int'(t.wide[39:32])) + (5 * t.name.len());
  endfunction

  function void fill_item(input int seed, output item_t t);
    t.b = byte'(seed);
    t.i = seed * 10;
    t.r = seed + 0.25;
    t.wide = {8'(seed), 32'(seed * 2)};
    t.name = "filled";
  endfunction

  function void grow_item(inout item_t t);
    t.b += 1;
    t.i += 1;
    t.r *= 2;
    t.wide += 1;
    t.name = {t.name, "+"};
  endfunction

  // a[0] is the first C element, so the weights land on the C positions.
  function int weigh_ints(input int a[3]);
    return a[0] + (2 * a[1]) + (3 * a[2]);
  endfunction

  function void scale_reals(inout real r[1:0]);
    r[0] *= 2;
    r[1] *= 3;
  endfunction

  function void name_all(output string s[2]);
    s[0] = "zero";
    s[1] = "one";
  endfunction

  int verdict;

  initial verdict = drive();

  final begin
    // One bit per crossing the foreign side checked, so a failure names the
    // crossing that did not survive.
    if (verdict !== 63)
      $fatal(1, "the foreign side reported %0d of 63 crossings", verdict);
    $display("All checks passed");
  end
endmodule
