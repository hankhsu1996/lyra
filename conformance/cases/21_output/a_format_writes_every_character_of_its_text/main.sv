// The characters of a format's text are written as they are written, a
// character the escape \0 gives included (LRM 21.2.1, 5.9.1). Where that text
// goes is what decides what is kept: a file takes every character, an
// integral variable and an array of bytes take every character by the rules
// for assigning a string literal to a variable, and a string drops the zero
// character, which it never holds (LRM 21.3.3, 5.9, 6.16).
module Top;
  int fd;
  int read_back[0:5];
  int expected_back[0:5] = '{"[", "a", 0, "b", "]", -1};
  string returned;
  string written;
  bit [31:0] into_integral;
  byte into_bytes[$];

  initial begin
    fd = $fopen("literal.bin", "wb");
    $fwrite(fd, "[a\0b]");
    $fclose(fd);
    fd = $fopen("literal.bin", "rb");
    foreach (read_back[i]) read_back[i] = $fgetc(fd);
    $fclose(fd);

    returned = $sformatf("x\0y");
    $sformat(written, "x\0y%0d", 7);
    $sformat(into_integral, "x\0y");
    $swrite(into_bytes, "x\0y");
  end

  final begin
    if (read_back != expected_back)
      $fatal(1, "the file held %p, expected [, a, a zero byte, b and ]",
             read_back);
    if (returned != "xy" || returned.len() !== 2)
      $fatal(1, "$sformatf returned %0d characters, expected x and y",
             returned.len());
    if (written != "xy7" || written.len() !== 3)
      $fatal(1, "a string destination held %0d characters, expected x, y and 7",
             written.len());
    if (into_integral !== 32'h0078_0079)
      $fatal(1, "an integral destination held %h, expected 00780079",
             into_integral);
    if (into_bytes.size() !== 3 || into_bytes[0] !== "x" ||
        into_bytes[1] !== 0 || into_bytes[2] !== "y")
      $fatal(1, "a queue of bytes held %p, expected x, a zero byte and y",
             into_bytes);
    $display("All checks passed");
  end
endmodule
