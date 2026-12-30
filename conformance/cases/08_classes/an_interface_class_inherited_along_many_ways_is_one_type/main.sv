// An interface class may extend several, and one reached along more than one of
// them is inherited once (LRM 8.26.6.3). Here each level extends the level
// before it both directly and through another interface class, so the ways down
// to the first double at every level, and an object of the class implementing
// the last is of every interface class on every way (LRM 8.26.5): a handle to
// it converts to each specialization the class was given and to no other (LRM
// 8.16, 8.25).

`define LEVEL(n, below) \
  interface class Beside``n #(type T = int) extends Level``below#(T); \
  endclass \
  interface class Level``n #(type T = int) \
      extends Beside``n#(T), Level``below#(T); \
  endclass

package p;
  interface class Level0 #(type T = int);
    pure virtual function int width();
  endclass

  `LEVEL(1, 0)
  `LEVEL(2, 1)
  `LEVEL(3, 2)
  `LEVEL(4, 3)
  `LEVEL(5, 4)
  `LEVEL(6, 5)
  `LEVEL(7, 6)
  `LEVEL(8, 7)
  `LEVEL(9, 8)
  `LEVEL(10, 9)
  `LEVEL(11, 10)
  `LEVEL(12, 11)
  `LEVEL(13, 12)
  `LEVEL(14, 13)
  `LEVEL(15, 14)
  `LEVEL(16, 15)
  `LEVEL(17, 16)
  `LEVEL(18, 17)
  `LEVEL(19, 18)
  `LEVEL(20, 19)
  `LEVEL(21, 20)
  `LEVEL(22, 21)
  `LEVEL(23, 22)
  `LEVEL(24, 23)
  `LEVEL(25, 24)
  `LEVEL(26, 25)
  `LEVEL(27, 26)
  `LEVEL(28, 27)

  class Item #(type T = int) implements Level28#(T);
    virtual function int width();
      return $bits(T);
    endfunction
  endclass
endpackage

module Top;
  import p::*;

  bit is_first, is_middle, is_other;
  int first_width, middle_width;

  initial begin
    automatic Item #(byte) item = new;
    automatic Level28 #(byte) last = item;
    automatic Level0 #(byte) first;
    automatic Beside15 #(byte) middle;
    automatic Level0 #(shortint) other;

    is_first = $cast(first, last);
    if (is_first) first_width = first.width();
    is_middle = $cast(middle, last);
    if (is_middle) middle_width = middle.width();
    is_other = $cast(other, last);
  end

  final begin
    if (!is_first || !is_middle)
      $fatal(1, "casts to the first level and one between answered %b and %b, expected 1 and 1",
             is_first, is_middle);
    if (first_width !== 8 || middle_width !== 8)
      $fatal(1, "calls through the two answered %0d and %0d, expected 8 and 8",
             first_width, middle_width);
    if (is_other)
      $fatal(1, "a cast to a level of another argument succeeded");
    $display("All checks passed");
  end
endmodule
