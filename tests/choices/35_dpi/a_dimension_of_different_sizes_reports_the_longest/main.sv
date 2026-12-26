// An array whose subarrays differ in size has no one range in the dimension
// they differ in. The C queries have the meaning of the array queries (LRM
// Annex H.12.2), which make asking for such a dimension an error (LRM 20.7.1),
// and the standard does not say what a C function answers there. Lyra answers
// the range of the longest subarray, so that a walk over it reaches every
// element, and an index a shorter one does not have answers NULL. This case
// holds Lyra to that.
module Top;
  import "DPI-C" function int describe(
      input int a[][], output int low, output int high, output int found);

  int rows[][];
  int size = -1;
  int low = -1;
  int high = -1;
  int found = -1;

  initial begin
    rows = new[3];
    rows[0] = new[2];
    rows[2] = new[3];
    size = describe(rows, low, high, found);
  end

  final begin
    if (size !== 3) $fatal(1, "the size was %0d, expected 3", size);
    if (low !== 0) $fatal(1, "the low bound was %0d, expected 0", low);
    if (high !== 2) $fatal(1, "the high bound was %0d, expected 2", high);
    if (found !== 5) $fatal(1, "a walk found %0d elements, expected 5", found);
    $display("All checks passed");
  end
endmodule
