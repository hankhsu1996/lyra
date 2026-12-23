// The query functions of an open array have the semantics of the array query
// functions of the language (LRM 20.7, Annex H.12.2). The increment of a
// fixed-size dimension is 1 where its left bound is at or above its right one,
// so also where it holds one element, and that of a dynamic array is -1 at
// every size. The low and high bounds follow from the increment, and the size
// is one more than their distance. The bounds of a declared range are any
// integers (LRM 7.4.2), so [0:-1] is two elements, while an empty dynamic
// array, whose left bound is 0 and whose right bound is -1, is none.
module Top;
  import "DPI-C" function void describe_line(
      input int a[], input int d, output int facts[7]);
  import "DPI-C" function void describe_rows(
      input int a[][], input int d, output int facts[7]);
  import "DPI-C" function void describe_vectors(
      input bit [] a[], input int d, output int facts[7]);
  // The formal sizes the outer dimension itself.
  import "DPI-C" function void describe_pairs(
      input int a[0:-1][], input int d, output int facts[7]);

  import "DPI-C" function int weigh(input int a[]);
  import "DPI-C" function void advance(inout int a[]);
  import "DPI-C" function void number(output int a[]);
  import "DPI-C" function void advance_rows(inout int a[][]);
  import "DPI-C" function void advance_pairs(inout int a[0:-1][]);

  int down_past_zero[0:-1];
  int up_to_zero[-1:0];
  int down_to_zero[1:0];
  int only_zero[0:0];
  int only_five[5:5];
  int only_below[-1:-1];
  int grown[];

  int rows[0:1][0:-1];
  int outer_past_zero[0:-1][2:2];
  int fixed_over_grown[2][];

  bit single_bits[2];
  bit [7:0] bytes[2];

  int pairs[2][3];
  int pairs_grown[][7:6];

  int facts[7];
  int weight;

  task automatic expect_facts(string what, int left, int right, int low,
                              int high, int increment, int size);
    if (facts[0] !== left)
      $fatal(1, "%s: left is %0d, expected %0d", what, facts[0], left);
    if (facts[1] !== right)
      $fatal(1, "%s: right is %0d, expected %0d", what, facts[1], right);
    if (facts[2] !== low)
      $fatal(1, "%s: low is %0d, expected %0d", what, facts[2], low);
    if (facts[3] !== high)
      $fatal(1, "%s: high is %0d, expected %0d", what, facts[3], high);
    if (facts[4] !== increment)
      $fatal(1, "%s: increment is %0d, expected %0d", what, facts[4],
             increment);
    if (facts[5] !== size)
      $fatal(1, "%s: size is %0d, expected %0d", what, facts[5], size);
    if (facts[6] !== size)
      $fatal(1, "%s: %0d indices from low to high, expected %0d", what,
             facts[6], size);
    foreach (facts[i]) facts[i] = -1000;
  endtask

  initial begin
    foreach (facts[i]) facts[i] = -1000;
    weight = -1000;

    // Dimensions of an array of one dimension.
    describe_line(only_five, 1, facts);
    expect_facts("[5:5]", 5, 5, 5, 5, 1, 1);
    describe_line(only_zero, 1, facts);
    expect_facts("[0:0]", 0, 0, 0, 0, 1, 1);
    describe_line(only_below, 1, facts);
    expect_facts("[-1:-1]", -1, -1, -1, -1, 1, 1);
    describe_line(up_to_zero, 1, facts);
    expect_facts("[-1:0]", -1, 0, -1, 0, -1, 2);
    describe_line(down_to_zero, 1, facts);
    expect_facts("[1:0]", 1, 0, 0, 1, 1, 2);

    // A dynamic array, holding none, one and two.
    describe_line(grown, 1, facts);
    expect_facts("an empty dynamic array", 0, -1, 0, -1, -1, 0);
    weight = weigh(grown);
    if (weight !== 0) $fatal(1, "an empty array weighs %0d", weight);
    advance(grown);
    if (grown.size() !== 0)
      $fatal(1, "an empty array came back holding %0d", grown.size());
    grown = new[1];
    describe_line(grown, 1, facts);
    expect_facts("a dynamic array of one", 0, 0, 0, 0, -1, 1);
    grown = new[2];
    describe_line(grown, 1, facts);
    expect_facts("a dynamic array of two", 0, 1, 0, 1, -1, 2);

    // [0:-1], alone.
    describe_line(down_past_zero, 1, facts);
    expect_facts("[0:-1]", 0, -1, -1, 0, 1, 2);
    down_past_zero[0] = 10;
    down_past_zero[-1] = 20;
    weight = weigh(down_past_zero);
    if (weight !== -20) $fatal(1, "[0:-1] weighs %0d, expected -20", weight);
    advance(down_past_zero);
    if (down_past_zero[0] !== 20 || down_past_zero[-1] !== 39)
      $fatal(1, "[0:-1] came back as %0d and %0d, expected 20 and 39",
             down_past_zero[0], down_past_zero[-1]);
    number(down_past_zero);
    if (down_past_zero[0] !== 50 || down_past_zero[-1] !== 49)
      $fatal(1, "[0:-1] was numbered %0d and %0d, expected 50 and 49",
             down_past_zero[0], down_past_zero[-1]);

    // [0:-1] as the inner dimension, and as the outer one.
    describe_rows(rows, 1, facts);
    expect_facts("the outer dimension over [0:-1]", 0, 1, 0, 1, -1, 2);
    describe_rows(rows, 2, facts);
    expect_facts("[0:-1] under a dimension", 0, -1, -1, 0, 1, 2);
    rows[0][0] = 1;
    rows[0][-1] = 2;
    rows[1][0] = 3;
    rows[1][-1] = 4;
    advance_rows(rows);
    if (rows[0][0] !== 2 || rows[0][-1] !== 3 || rows[1][0] !== 16 ||
        rows[1][-1] !== 17)
      $fatal(1, "rows came back as %0d %0d %0d %0d, expected 2 3 16 17",
             rows[0][0], rows[0][-1], rows[1][0], rows[1][-1]);

    describe_rows(outer_past_zero, 1, facts);
    expect_facts("[0:-1] over a dimension", 0, -1, -1, 0, 1, 2);
    describe_rows(outer_past_zero, 2, facts);
    expect_facts("[2:2] under a dimension", 2, 2, 2, 2, 1, 1);
    outer_past_zero[0][2] = 5;
    outer_past_zero[-1][2] = 6;
    advance_rows(outer_past_zero);
    if (outer_past_zero[0][2] !== 12 || outer_past_zero[-1][2] !== 4)
      $fatal(1, "outer_past_zero came back as %0d %0d, expected 12 4",
             outer_past_zero[0][2], outer_past_zero[-1][2]);

    // A dynamic array under a fixed-size dimension.
    describe_rows(fixed_over_grown, 1, facts);
    expect_facts("a dimension over empty arrays", 0, 1, 0, 1, -1, 2);
    describe_rows(fixed_over_grown, 2, facts);
    expect_facts("an empty array under a dimension", 0, -1, 0, -1, -1, 0);
    foreach (fixed_over_grown[i]) fixed_over_grown[i] = new[1];
    describe_rows(fixed_over_grown, 2, facts);
    expect_facts("an array of one under a dimension", 0, 0, 0, 0, -1, 1);

    // The packed part is dimension 0, normalized to [width-1:0].
    describe_vectors(single_bits, 0, facts);
    expect_facts("a packed part of one bit", 0, 0, 0, 0, 1, 1);
    describe_vectors(bytes, 0, facts);
    expect_facts("a packed part of eight bits", 7, 0, 0, 7, 1, 8);

    // The dimension the formal sizes reports the formal's range.
    describe_pairs(pairs, 1, facts);
    expect_facts("a formal's [0:-1]", 0, -1, -1, 0, 1, 2);
    describe_pairs(pairs, 2, facts);
    expect_facts("the dimension under a formal's", 0, 2, 0, 2, -1, 3);
    // The actual may be a dynamic array too, and the dimension under it still
    // reports the range the actual declares.
    pairs_grown = new[2];
    describe_pairs(pairs_grown, 1, facts);
    expect_facts("a formal's [0:-1] over a dynamic array", 0, -1, -1, 0, 1, 2);
    describe_pairs(pairs_grown, 2, facts);
    expect_facts("[7:6] under a dynamic array", 7, 6, 6, 7, 1, 2);
    // Elements correspond left to right (LRM 7.6), so pairs[0] is the element
    // the formal's index 0 names, and pairs[1] the one its -1 does.
    foreach (pairs[i, j]) pairs[i][j] = 100;
    advance_pairs(pairs);
    foreach (pairs[i, j])
      if (pairs[i][j] !== 200 - i * 10 + j)
        $fatal(1, "pairs[%0d][%0d] came back as %0d, expected %0d", i, j,
               pairs[i][j], 200 - i * 10 + j);
    $display("All checks passed");
  end
endmodule
