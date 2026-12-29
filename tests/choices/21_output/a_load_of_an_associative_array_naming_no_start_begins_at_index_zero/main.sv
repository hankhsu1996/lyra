// A load naming no address begins at the lowest address in the memory (LRM
// 21.3.4.4, 21.4), which the standard does not say of an associative array: it
// has no declared range, and holds only the entries it was given. Lyra begins
// at index 0, whatever the array holds and whether its index type has negative
// indices, for $fread as for $readmemh.
module Top;
  int fd;
  bit [7:0] words[int] = '{-7: 8'hee, 50: 8'hff};
  bit [7:0] bytes[int] = '{-7: 8'hee, 50: 8'hff};
  bit [7:0] counted[int];

  initial begin
    fd = $fopen("two.hex", "w");
    $fwrite(fd, "41 42\n");
    $fclose(fd);
    $readmemh("two.hex", words);
    if (words.num() != 4 || words[0] !== 8'h41 || words[1] !== 8'h42 ||
        words[-7] !== 8'hee || words[50] !== 8'hff)
      $fatal(1, "$readmemh made %p", words);

    fd = $fopen("two.bin", "wb");
    $fwrite(fd, "AB");
    $fclose(fd);
    fd = $fopen("two.bin", "rb");
    if ($fread(bytes, fd) != 2 || bytes != words)
      $fatal(1, "$fread made %p", bytes);
    $fclose(fd);

    fd = $fopen("two.bin", "rb");
    if ($fread(counted, fd, , 1) != 1 || counted.num() != 1 ||
        counted[0] !== 8'h41)
      $fatal(1, "$fread of one word made %p", counted);
    $fclose(fd);
    $display("All checks passed");
  end
endmodule
