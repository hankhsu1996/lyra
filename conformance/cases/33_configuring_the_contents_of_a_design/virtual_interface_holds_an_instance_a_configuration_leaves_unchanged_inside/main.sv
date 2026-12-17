// @top: cfg
//
// A virtual interface can be assigned an interface instance of the same type
// (LRM 25.9), and a configuration selecting the design does not change that
// for an instance whose own hierarchy it leaves as the interface's definition
// and parameters make it (LRM 33.4): one no rule names, one beside an instance
// a rule names, one inside a module a rule sets a parameter of, one inside a
// module handed to another configuration, an element of an instance array, one
// whose parameter a rule sets to what the handle's type names, and one whose
// cell a cell clause binds to another interface, held by a handle of that
// interface's type. A rule changing an instance inside another instance of the
// interface changes that instance alone.
interface Inner #(
    parameter int W = 1
);
  logic [W-1:0] data;
endinterface

interface Bus #(
    parameter int W = 1
);
  logic [W-1:0] data;
  Inner n ();
endinterface

interface Old;
  int which = 1;
endinterface

interface New;
  int which = 2;
endinterface

module Leaf #(
    parameter int X = 1
);
endmodule

module Mid #(
    parameter int X = 1
);
  Bus b ();
endmodule

module Sub;
  Bus b ();
endmodule

module Top;
  Bus changed ();
  Bus plain ();
  Leaf leaf ();
  Mid mid ();
  Sub sub ();
  Bus arr[2] ();
  Bus #(.W(1)) wide ();
  Old cell_bound ();

  virtual Bus v;
  virtual Bus #(4) v_wide;
  virtual New v_new;

  int through_plain = 0;
  int through_mid = 0;
  int through_sub = 0;
  int through_arr = 0;
  int wide_width = 0;
  int old_which = 0;

  initial begin
    v = plain;
    v.data = 1'b1;
    v.n.data = 1'b1;
    through_plain = $bits(v.n.data);

    v = mid.b;
    v.data = 1'b1;
    through_mid = v.data;

    v = sub.b;
    v.data = 1'b1;
    through_sub = v.data;

    v = arr[1];
    v.data = 1'b1;
    through_arr = v.data;

    v_wide = wide;
    v_wide.data = 4'h9;
    wide_width = $bits(v_wide.data);

    v_new = cell_bound;
    old_which = v_new.which;

    changed.n.data = 4'hf;
  end

  final begin
    if (plain.data !== 1'b1 || plain.n.data !== 1'b1) $fatal(1, "a write through the handle did not reach plain");
    if (through_plain !== 1) $fatal(1, "plain.n read %0d bits through the handle, expected 1", through_plain);
    if (mid.b.data !== 1'b1 || through_mid !== 1) $fatal(1, "a write through the handle did not reach mid.b");
    if (sub.b.data !== 1'b1 || through_sub !== 1) $fatal(1, "a write through the handle did not reach sub.b");
    if (arr[1].data !== 1'b1 || arr[0].data !== 1'bx) $fatal(1, "a write through the handle reached the wrong element");
    if (wide_width !== 4 || wide.data !== 4'h9) $fatal(1, "wide had width %0d and data %h, expected 4 and 9", wide_width, wide.data);
    if (old_which !== 2) $fatal(1, "the cell clause bound cell_bound to %0d, expected 2", old_which);
    if ($bits(changed.n.data) !== 4 || changed.n.data !== 4'hf) $fatal(1, "changed.n was not set to 4 bits");
    if ($bits(plain.n.data) !== 1) $fatal(1, "the rule for changed.n reached plain.n");
    $display("All checks passed");
  end
endmodule

config cfg_sub;
  design work.Sub;
  default liblist work;
endconfig

config cfg;
  design work.Top;
  default liblist work;
  instance Top.leaf use #(.X(2));
  instance Top.mid use #(.X(2));
  instance Top.sub use work.cfg_sub:config;
  instance Top.wide use #(.W(4));
  instance Top.changed.n use #(.W(4));
  cell Old use New;
endconfig
