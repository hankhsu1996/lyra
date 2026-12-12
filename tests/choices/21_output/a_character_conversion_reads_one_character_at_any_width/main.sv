// A field width is the most characters a field may take (LRM 21.3.4.3), and
// %c matches "a single character, whose 8-bit ASCII value is returned". The
// clause does not say what a width larger than one asks of %c. Lyra reads it
// as the bound it is on every other field, so %3c still reads one character,
// and the next conversion reads from the character after it.
module Top;
  byte character;
  string rest;
  int matched;

  initial begin
    matched = $sscanf("abc", "%3c%s", character, rest);
  end

  final begin
    if (matched !== 2)
      $fatal(1, "%%3c and %%s returned %0d, expected 2", matched);
    if (character !== "a")
      $fatal(1, "%%3c of abc read %0d, expected the code of a", character);
    if (rest != "bc")
      $fatal(1, "the field after %%3c was '%s', expected 'bc'", rest);
    $display("All checks passed");
  end
endmodule
