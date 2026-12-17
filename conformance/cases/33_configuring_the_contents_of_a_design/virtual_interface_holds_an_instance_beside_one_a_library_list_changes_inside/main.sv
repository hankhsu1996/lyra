// @top: cfg
//
// A library list set on an instance is inherited by everything below it (LRM
// 33.4.1.5), so it can bind the instance inside one interface instance to a
// cell of another library than the instance inside another is bound to. The
// interface instance the list leaves alike is still an interface instance of
// a virtual interface's type, so it can be assigned and reached through the
// handle (LRM 25.9), while the other holds the cell its list chose.
interface Outer;
  Inner n ();
  int tag;
endinterface

module Top;
  Outer listed ();
  Outer plain ();
  virtual Outer v;

  int width_through_handle = 0;

  initial begin
    v = plain;
    v.tag = 5;
    v.n.data = 1'b1;
    width_through_handle = $bits(v.n.data);
    listed.n.data = 2'b11;
  end

  final begin
    if (width_through_handle !== 1) $fatal(1, "the handle reported width %0d, expected 1", width_through_handle);
    if (plain.tag !== 5) $fatal(1, "plain.tag was %0d, expected 5", plain.tag);
    if (plain.n.data !== 1'b1) $fatal(1, "plain.n.data was %b, expected 1", plain.n.data);
    if ($bits(listed.n.data) !== 2) $fatal(1, "listed.n is %0d bits, expected lib2's 2", $bits(listed.n.data));
    if (listed.n.data !== 2'b11) $fatal(1, "listed.n.data was %b, expected 11", listed.n.data);
    $display("All checks passed");
  end
endmodule

config cfg;
  design work.Top;
  default liblist work lib1 lib2;
  instance Top.listed liblist work lib2 lib1;
endconfig
