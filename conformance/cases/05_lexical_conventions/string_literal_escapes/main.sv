// An escape sequence in a string literal stands for the one character Table
// 5-1 gives it, and the characters after it are characters of their own: an
// octal escape ends after three digits, a hexadecimal one after two, and a
// control character's escape ends where the table says, whatever digit or
// letter follows it (LRM 5.9.1).
module Top;
  string s;
  byte expected[12] = '{8'h0c, "1", 8'h0b, "2", 8'h07, "3", 8'h01, "4",
                        8'h07, "a", 8'h0a, "b"};

  initial begin
    s = "\f1\v2\a3\0014\x07a\nb";
    if (s.len() != 12) $fatal(1, "the string holds %0d characters, expected 12", s.len());
    foreach (expected[i])
      if (s[i] != expected[i])
        $fatal(1, "character %0d is %0d, expected %0d", i, s[i], expected[i]);
    $display("All checks passed");
  end
endmodule
