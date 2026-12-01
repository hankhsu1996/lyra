// A %s conversion reads into an unpacked array of bytes (LRM 21.3.4.3), and of
// one too small for the text the clause says only that "in general, the LSBs
// are transferred", naming no end of an array as its least significant. Lyra
// stores the text as an assignment of it would (LRM 5.9), as $swrite stores
// its text (LRM 21.3.3): the first character at the array's left bound, a
// longer text losing its last characters and a shorter one leaving zero
// elements after it.
module Top;
  byte narrow[0:1];
  byte wide[0:3];
  int matched;
  int fd;

  initial begin
    wide = '{1, 2, 3, 4};
    matched = $sscanf("abcd ef", "%s %s", narrow, wide);

    if (matched !== 2)
      $fatal(1, "two conversions matched %0d times, expected 2", matched);
    if (narrow[0] !== "a" || narrow[1] !== "b")
      $fatal(1, "the narrower array held %p, expected a and b", narrow);
    if (wide[0] !== "e" || wide[1] !== "f" || wide[2] !== 0 || wide[3] !== 0)
      $fatal(1, "the wider array held %p, expected e, f then zeros", wide);

    fd = $fopen("text_scanned_into_a_fixed_array_of_bytes.txt", "w");
    $fdisplay(fd, "ghij");
    $fclose(fd);
    fd = $fopen("text_scanned_into_a_fixed_array_of_bytes.txt", "r");
    matched = $fscanf(fd, "%s", narrow);
    $fclose(fd);
    if (matched !== 1 || narrow[0] !== "g" || narrow[1] !== "h")
      $fatal(1, "$fscanf matched %0d and stored %p, expected 1 and g, h",
             matched, narrow);
    $display("All checks passed");
  end
endmodule
