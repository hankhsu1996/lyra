// %u reads the unformatted form %u writes (LRM 21.3.4.3, 21.2.1.1): the value in
// 32-bit units, the least significant unit first, each in the machine's own
// byte order, and as many units as the variable needs. The clause says white
// space leading a field is ignored "for all descriptors except the character
// c", but binary data has no field of characters, and a byte that reads as
// white space is as much a part of a value as any other. Lyra reads the bytes
// as they stand, skipping none, and on this machine the least significant byte
// comes first.
module Top;
  bit [31:0] two_state;
  bit [11:0] narrow;
  int matched;

  initial begin
    matched = $sscanf(" ABCDEFG", "%u%U", two_state, narrow);
  end

  final begin
    if (matched !== 2)
      $fatal(1, "two binary conversions returned %0d, expected 2", matched);
    if (two_state !== 32'h4342_4120)
      $fatal(1, "%%u of ' ABC' read %h, expected 43424120", two_state);
    if (narrow !== 12'h544)
      $fatal(1, "%%U of 'DEFG' into 12 bits read %h, expected 544", narrow);
    $display("All checks passed");
  end
endmodule
