// Every unsized dimension of an open array formal takes the actual's
// corresponding dimension (LRM 7.7, 35.5.6.1), so an actual whose elements are
// themselves dynamic arrays crosses at the size its elements have, each
// dimension reported through the handle (Annex H.12.2), and an output or inout
// one is that size after the call. An actual with no elements has no elements
// in any dimension below. A dimension the formal sizes reports the range it
// declares, its left bound naming the actual's leftmost element (LRM 7.6).
module Top;
  import "DPI-C" function int shape_of(input byte a[][]);
  import "DPI-C" function void doubled(inout byte a[][]);
  import "DPI-C" function int sized_shape_of(input byte a[1:0][]);
  import "DPI-C" function void sized_doubled(inout byte a[1:0][]);
  import "DPI-C" function void numbered(output int a[][]);
  import "DPI-C" function real weighted(input real a[][]);

  byte rows[][];
  byte wide[3][];
  byte none[][];
  int counted[][];
  real reals[2][];
  byte sized[][];
  int sized_shape;
  int rows_shape;
  int wide_shape;
  int none_shape;
  real total;

  initial begin
    rows = new[2];
    foreach (rows[i]) rows[i] = new[3];
    foreach (rows[i, j]) rows[i][j] = byte'(i * 3 + j + 1);
    rows_shape = shape_of(rows);
    doubled(rows);

    foreach (wide[i]) wide[i] = new[2];
    foreach (wide[i, j]) wide[i][j] = byte'(i * 2 + j + 1);
    wide_shape = shape_of(wide);
    doubled(wide);

    none_shape = shape_of(none);

    counted = new[2];
    foreach (counted[i]) counted[i] = new[2];
    numbered(counted);

    foreach (reals[i]) reals[i] = new[2];
    foreach (reals[i, j]) reals[i][j] = i * 2 + j + 0.5;
    total = weighted(reals);

    sized = new[2];
    foreach (sized[i]) sized[i] = new[3];
    foreach (sized[i, j]) sized[i][j] = byte'(i * 3 + j + 1);
    sized_shape = sized_shape_of(sized);
    sized_doubled(sized);
  end

  final begin
    if (rows_shape !== 203) $fatal(1, "rows crossed as %0d, expected 203", rows_shape);
    if (wide_shape !== 302) $fatal(1, "wide crossed as %0d, expected 302", wide_shape);
    if (none_shape !== 0) $fatal(1, "none crossed as %0d, expected 0", none_shape);
    if (rows.size() !== 2) $fatal(1, "rows has %0d elements", rows.size());
    foreach (rows[i]) begin
      if (rows[i].size() !== 3) $fatal(1, "rows[%0d] has %0d elements", i, rows[i].size());
      foreach (rows[i][j])
        if (rows[i][j] !== byte'((i * 3 + j + 1) * 2))
          $fatal(1, "rows[%0d][%0d] was %0d", i, j, rows[i][j]);
    end
    foreach (wide[i]) begin
      if (wide[i].size() !== 2) $fatal(1, "wide[%0d] has %0d elements", i, wide[i].size());
      foreach (wide[i][j])
        if (wide[i][j] !== byte'((i * 2 + j + 1) * 2))
          $fatal(1, "wide[%0d][%0d] was %0d", i, j, wide[i][j]);
    end
    foreach (counted[i, j])
      if (counted[i][j] !== i * 2 + j + 1)
        $fatal(1, "counted[%0d][%0d] was %0d", i, j, counted[i][j]);
    if (total != 1 * 0.5 + 2 * 1.5 + 3 * 2.5 + 4 * 3.5)
      $fatal(1, "the weighted total was %f, expected 25", total);
    if (sized_shape !== 11003)
      $fatal(1, "sized crossed as %0d, expected 11003", sized_shape);
    foreach (sized[i, j])
      if (sized[i][j] !== byte'((i * 3 + j + 1) * 2))
        $fatal(1, "sized[%0d][%0d] was %0d", i, j, sized[i][j]);
    $display("All checks passed");
  end
endmodule
