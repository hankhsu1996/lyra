// $ferror writes a description of the error the most recent file I/O operation
// met into a packed array of at least 640 bits, as it does into a string. When
// that operation met no error it returns zero and clears the variable (LRM
// 21.3.7). The text is right-justified in the variable (LRM 5.9), so read back
// as a string it is the description the string form gives.
module Top;
  int fd;
  int bad_seek;
  logic [1023:0] described;
  logic [1023:0] cleared;
  string as_string;
  int code;
  int string_code;
  int cleared_code;

  initial begin
    fd = $fopen("packed_errors.txt", "w");
    $fwrite(fd, "data");
    bad_seek = $fseek(fd, -1, 0);
    code = $ferror(fd, described);
    string_code = $ferror(fd, as_string);
    void'($fseek(fd, 0, 0));
    cleared = '1;
    cleared_code = $ferror(fd, cleared);
    $fclose(fd);
  end

  final begin
    if (bad_seek !== -1)
      $fatal(1, "$fseek before the file start returned %0d", bad_seek);
    if (code === 0 || code !== string_code)
      $fatal(1, "the code was %0d, and %0d beside a string", code, string_code);
    if (as_string.len() == 0 || string'(described) != as_string)
      $fatal(1, "the description was '%s', and '%s' in a string",
             string'(described), as_string);
    if (cleared_code !== 0)
      $fatal(1, "the code after a successful seek was %0d", cleared_code);
    if (cleared !== '0)
      $fatal(1, "the variable was not cleared: %h", cleared);
    $display("All checks passed");
  end
endmodule
