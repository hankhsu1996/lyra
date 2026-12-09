// An unpacked array passed to a formal of fixed size crosses as a C array of
// its elements, each as an individual value of its type crosses, in natural
// order: the element at the lowest index of the formal's range first, whatever
// the direction of that range (LRM Annex H.7.3). It is passed by a pointer to
// that first element in every direction (H.8.4, H.8.7, H.8.8), a packed
// element in canonical form (H.7.7) and a string as `const char*` (H.8.10.1).
module Top;
  import "DPI-C" function int weigh(input int a[4]);
  import "DPI-C" function void scale(inout real m[2][3]);
  import "DPI-C" function void count_up(output byte d[3:0]);
  import "DPI-C" function int total_length(input string words[3]);
  import "DPI-C" function void name_all(output string words[2]);
  import "DPI-C" function void flip(inout bit [39:0] p[2]);

  int ints[3:0];
  real grid[2][3];
  byte down[3:0];
  byte up[0:3];
  string words[3];
  string named[2];
  bit [39:0] wide[2];
  int weighed;
  int length;

  initial begin
    // ints[3] is the formal's a[0], so the weights land on the actual's
    // elements from its left.
    ints = '{1, 2, 3, 4};
    weighed = weigh(ints);
    foreach (grid[i, j]) grid[i][j] = i * 3 + j;
    scale(grid);
    count_up(down);
    count_up(up);
    words = '{"a", "bc", "def"};
    length = total_length(words);
    name_all(named);
    wide = '{40'h12_3456_789a, 40'hff_0000_0001};
    flip(wide);
  end

  final begin
    if (weighed !== 1 * 1 + 2 * 2 + 3 * 3 + 4 * 4)
      $fatal(1, "the weighed total was %0d, expected 30", weighed);
    foreach (grid[i, j])
      if (grid[i][j] != (i * 3 + j) * (j + 1))
        $fatal(1, "grid[%0d][%0d] was %f", i, j, grid[i][j]);
    // C index i is the formal's d[i]: the actual's rightmost element of a
    // descending range, its leftmost of an ascending one.
    foreach (down[i]) if (down[i] !== i) $fatal(1, "down[%0d] was %0d", i, down[i]);
    foreach (up[i]) if (up[i] !== 3 - i) $fatal(1, "up[%0d] was %0d", i, up[i]);
    if (length !== 1 * 1 + 2 * 2 + 3 * 3)
      $fatal(1, "the weighted length was %0d, expected 14", length);
    if (named[0] != "first" || named[1] != "second")
      $fatal(1, "named was %p, expected '{\"first\", \"second\"}", named);
    if (wide[0] !== 40'h12_3456_7899 || wide[1] !== 40'h00_ffff_fffe)
      $fatal(1, "wide was %p", wide);
    $display("All checks passed");
  end
endmodule
