// An imported function may be declared pure, which asserts that its result
// depends solely on the values of its input arguments and that it has no side
// effect whatsoever. A tool is then free to drop a call whose result is not
// needed, or to answer one from the result of an earlier call, but only where
// the earlier call had the same input values -- so calls differing in any
// argument, or in the order of two arguments, still answer differently. Only a
// nonvoid function with no output and no inout argument may be declared pure
// (LRM 35.5.1.3, 35.5.2). An input too wide to pass by value is passed by
// reference, read-only (Annex H.8.7), and the result depends on it all the
// same.
module Top;
  import "DPI-C" pure function int blend(input int a, input int b);
  import "DPI-C" pure function int low_word(input bit [99:0] v);

  int first;
  int second;
  int repeated;
  int swapped;
  int wide;
  int wide_other;

  initial begin
    first = blend(3, 5);
    second = blend(4, 5);
    repeated = blend(3, 5);
    swapped = blend(5, 3);
    wide = low_word(100'd7);
    wide_other = low_word(100'd9);
  end

  final begin
    if (first !== 305) $fatal(1, "first was %0d, expected 305", first);
    if (second !== 405) $fatal(1, "second was %0d, expected 405", second);
    if (repeated !== 305)
      $fatal(1, "repeated was %0d, expected 305", repeated);
    if (swapped !== 503) $fatal(1, "swapped was %0d, expected 503", swapped);
    if (wide !== 7) $fatal(1, "wide was %0d, expected 7", wide);
    if (wide_other !== 9)
      $fatal(1, "wide_other was %0d, expected 9", wide_other);
    $display("All checks passed");
  end
endmodule
