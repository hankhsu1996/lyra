// `$sscanf` reads its text from an integral value (LRM 21.3.4.3), and no clause
// says whether the value's zero bytes are characters of that text or are left
// out, as a string leaves them out (LRM 6.16). Lyra reads every byte, so a null
// inside the value is the white space the clause makes one for `$sscanf`, and
// the nulls that fill it on the left of a shorter literal (LRM 5.9) are white
// space that `%c` reads and every other conversion skips.
module Top;
  bit [23:0] numbers;
  bit [31:0] padded;
  int count;
  int first;
  int second;
  byte character = "?";

  initial begin
    numbers = {"1", 8'h00, "2"};
    count = $sscanf(numbers, "%d%d", first, second);
    if (count !== 2 || first !== 1 || second !== 2)
      $fatal(1, "a null inside gave %0d items, %0d and %0d, expected 1 and 2",
             count, first, second);

    padded = "ab";
    count = $sscanf(padded, "%c", character);
    if (count !== 1 || character !== 0)
      $fatal(1, "%%c of a padded value gave %0d items and %0d, expected 1 and 0",
             count, character);
    $display("All checks passed");
  end
endmodule
