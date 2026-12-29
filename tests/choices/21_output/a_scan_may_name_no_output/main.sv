// The syntax of a scan names a set of output arguments, and the standard does
// not say whether the set may be empty (LRM 21.3.4.3). Lyra takes a scan with
// none, as C does. It reads what its format matches, so a file is left standing
// after it, and it assigns no input item, so it returns 0, or -1 where the
// input ends before the first conversion.
module Top;
  int matched;
  int nothing_left;
  int from_file;
  int after;
  int value;
  int fd;

  initial begin
    matched = $sscanf("5 apples", "%*d apples");
    nothing_left = $sscanf("", "%*d");

    fd = $fopen("scan_with_no_output.txt", "w+");
    $fwrite(fd, "header 12 34");
    void'($rewind(fd));
    from_file = $fscanf(fd, "header %*d");
    after = $fscanf(fd, "%d", value);
    $fclose(fd);

    if (matched !== 0) $fatal(1, "matched was %0d, expected 0", matched);
    if (nothing_left !== -1)
      $fatal(1, "nothing_left was %0d, expected -1", nothing_left);
    if (from_file !== 0) $fatal(1, "from_file was %0d, expected 0", from_file);
    if (after !== 1 || value !== 34)
      $fatal(1, "the scan after it returned %0d and read %0d, expected 1 and 34",
             after, value);
    $display("All checks passed");
  end
endmodule
