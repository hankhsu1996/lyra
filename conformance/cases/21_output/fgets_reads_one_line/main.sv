// $fgets reads characters into a string until a newline is read and
// transferred into it, or until end of file, and returns the number of
// characters read. The newline that ends a line is part of what it delivers; a
// final line without one is delivered without it (LRM 21.3.4.2). A zero byte
// the line holds is a character read, and a string drops it as it drops one
// assigned to it (LRM 6.16). The count is a value like any other, so the call
// stands as an operand where it is read.
module Top;
  int fd;
  string first_line;
  string second_line;
  int first_count;
  int second_count;
  string again;
  bit read_as_operand;
  string holding_a_zero;
  int holding_a_zero_count;

  initial begin
    fd = $fopen("lines.txt", "w");
    $fwrite(fd, "hello\ntail");
    $fclose(fd);

    fd = $fopen("lines.txt", "r");
    first_count = $fgets(first_line, fd);
    second_count = $fgets(second_line, fd);
    $fclose(fd);

    fd = $fopen("lines.txt", "r");
    read_as_operand = $fgets(again, fd) == 6;
    $fclose(fd);

    fd = $fopen("zero.bin", "wb");
    $fwrite(fd, "a%cb\n", 8'h00);
    $fclose(fd);
    fd = $fopen("zero.bin", "rb");
    holding_a_zero_count = $fgets(holding_a_zero, fd);
    $fclose(fd);
  end

  final begin
    if (first_count !== 6)
      $fatal(1, "the first line's count was %0d, expected 6", first_count);
    if (first_line != "hello\n")
      $fatal(1, "the first line was '%s', expected it to keep its newline",
             first_line);
    if (second_count !== 4)
      $fatal(1, "the second line's count was %0d, expected 4", second_count);
    if (second_line != "tail")
      $fatal(1, "the second line was '%s', expected 'tail'", second_line);
    if (read_as_operand !== 1'b1)
      $fatal(1, "the count compared where it was read did not equal 6");
    if (holding_a_zero_count !== 4)
      $fatal(1, "a line holding a zero byte counted %0d, expected 4",
             holding_a_zero_count);
    if (holding_a_zero != "ab\n" || holding_a_zero.len() !== 3)
      $fatal(1, "a line holding a zero byte read as %0d characters, expected 3",
             holding_a_zero.len());
    $display("All checks passed");
  end
endmodule
