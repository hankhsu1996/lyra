// %s prints its argument as a string. An integral argument is read as a
// sequence of 8-bit ASCII codes, one character per byte, right-justified so
// that the value's rightmost bit is the last character's least significant
// bit, and its leading zeros are never printed; the argument may equally be of
// string type (LRM 21.2.1.7). A string shorter than the integral holding it
// leaves zero bytes on the left (LRM 5.9), which therefore print nothing, while
// a zero byte after the first character keeps its column. A byte holding an
// unknown or high-impedance bit reads as the zero a 2-state reading of it
// gives (LRM 6.11.2).
module Top;
  string word;
  logic [23:0] three_letters;
  bit [31:0] four_letters;
  bit [31:0] two_letters;
  bit [31:0] no_letters;
  bit [8*12:1] wider_than_a_word;
  logic [23:0] unknown_first;
  logic [23:0] high_impedance_first;

  string word_text;
  string three_letters_text;
  string four_letters_text;
  string two_letters_text;
  string two_letters_left_text;
  string zero_after_a_letter_text;
  string no_letters_text;
  string wider_than_a_word_text;
  string unknown_first_text;
  string high_impedance_first_text;

  initial begin
    word = "hello";
    three_letters = 24'h41_42_43;
    four_letters = 32'h54_45_53_54;
    two_letters = "ab";
    no_letters = 0;
    wider_than_a_word = "Hi";
    unknown_first = {8'hxx, "ab"};
    high_impedance_first = {8'hzz, "ab"};

    word_text = $sformatf("%s", word);
    three_letters_text = $sformatf("got: %s end", three_letters);
    four_letters_text = $sformatf("[%s]", four_letters);
    two_letters_text = $sformatf("[%s]", two_letters);
    two_letters_left_text = $sformatf("[%-6s]", two_letters);
    zero_after_a_letter_text = $sformatf("[%s]", 16'h41_00);
    no_letters_text = $sformatf("[%s]", no_letters);
    wider_than_a_word_text = $sformatf("[%s]", wider_than_a_word);
    unknown_first_text = $sformatf("[%s]", unknown_first);
    high_impedance_first_text = $sformatf("[%s]", high_impedance_first);
  end

  final begin
    if (word_text != "hello")
      $fatal(1, "a string operand gave '%s', expected hello", word_text);
    if (three_letters_text != "got: ABC end")
      $fatal(1, "a 24-bit operand gave '%s', expected got: ABC end",
             three_letters_text);
    if (four_letters_text != "[TEST]")
      $fatal(1, "a 32-bit operand gave '%s', expected [TEST]",
             four_letters_text);
    if (two_letters_text != "[ab]")
      $fatal(1, "two letters in 32 bits gave '%s', expected [ab]",
             two_letters_text);
    if (two_letters_left_text != "[ab    ]")
      $fatal(1, "two letters left-justified in 6 gave '%s', expected [ab    ]",
             two_letters_left_text);
    if (zero_after_a_letter_text != "[A ]")
      $fatal(1, "a zero byte after a letter gave '%s', expected [A ]",
             zero_after_a_letter_text);
    if (no_letters_text != "[]")
      $fatal(1, "a value of zero bytes only gave '%s', expected []",
             no_letters_text);
    if (wider_than_a_word_text != "[Hi]")
      $fatal(1, "two letters in 96 bits gave '%s', expected [Hi]",
             wider_than_a_word_text);
    if (unknown_first_text != "[ab]")
      $fatal(1, "an unknown first byte gave '%s', expected [ab]",
             unknown_first_text);
    if (high_impedance_first_text != "[ab]")
      $fatal(1, "a high-impedance first byte gave '%s', expected [ab]",
             high_impedance_first_text);
    $display("All checks passed");
  end
endmodule
