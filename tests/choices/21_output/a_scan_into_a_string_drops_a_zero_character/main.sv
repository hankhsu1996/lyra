// A string holds no NUL (LRM 6.16), and a scan stores what it read into a
// string variable as the language converts that kind of value to a string
// (LRM 21.3.4.3). Under `$fscanf` a zero byte is no white space, so a %s field
// can hold one, and a %c can read one; the clause does not say what the string
// then holds. Lyra drops the NUL, as a string literal assigned to a string
// variable drops every "\0" and a cast of an integral value to a string drops
// every zero byte, and keeps the other characters.
module Top;
  int fd;
  int matched;
  string word;
  string character;
  string letter;

  initial begin
    fd = $fopen("zero.txt", "w");
    $fwrite(fd, "A%cB C%c", 8'h00, 8'h00);
    $fclose(fd);
    fd = $fopen("zero.txt", "r");
    matched = $fscanf(fd, "%s %c%c", word, letter, character);
    $fclose(fd);
  end

  final begin
    if (matched !== 3)
      $fatal(1, "%%s and two %%c returned %0d, expected 3", matched);
    if (word != "AB" || word.len() !== 2)
      $fatal(1, "a field holding a zero byte read %0d characters, expected AB",
             word.len());
    if (letter != "C")
      $fatal(1, "%%c of C into a string read '%s', expected 'C'", letter);
    if (character.len() !== 0)
      $fatal(1, "%%c of a zero byte into a string read %0d characters",
             character.len());
    $display("All checks passed");
  end
endmodule
