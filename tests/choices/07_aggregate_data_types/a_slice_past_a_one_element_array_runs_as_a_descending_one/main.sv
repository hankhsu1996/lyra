// A slice that lies partly outside its array has elements the array does not
// hold, and the standard does not say what becomes of the others. Lyra keeps
// those the array holds where the slice's indices put them. Which end that is
// follows the way the dimension runs, and one whose two bounds are equal
// runs as a descending one does (LRM 20.7), however it was written: `[1]`
// declares `[0:0]` (LRM 7.4.2).
module Top;
  int written_as_range [0:0];
  int written_as_size [1];
  int at_5 [5:5];
  int up [2];
  int down [2];
  int i;

  initial begin
    written_as_range[0] = 7;
    written_as_size[0] = 8;
    at_5[5] = 9;

    i = 0;
    up = written_as_range[i +: 2];
    down = written_as_range[i -: 2];
    if (up[0] !== 0 || up[1] !== 7 || down[0] !== 7 || down[1] !== 0)
      $fatal(1, "[0:0] gave %p up and %p down, expected '{0, 7} '{7, 0}",
             up, down);

    up = written_as_size[i +: 2];
    if (up[0] !== 0 || up[1] !== 8)
      $fatal(1, "[1] gave %p up, expected '{0, 8}", up);

    i = 5;
    up = at_5[i +: 2];
    if (up[0] !== 0 || up[1] !== 9)
      $fatal(1, "[5:5] gave %p up, expected '{0, 9}", up);

    i = 0;
    up = '{3, 4};
    written_as_range[i +: 2] = up;
    if (written_as_range[0] !== 4)
      $fatal(1, "writing '{3, 4} up from 0 left %0d, expected 4",
             written_as_range[0]);
    $display("All checks passed");
  end
endmodule
