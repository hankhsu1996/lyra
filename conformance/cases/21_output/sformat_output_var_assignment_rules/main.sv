// The formatted text reaches the output variable under the rules for assigning
// a string literal to a variable. An integral destination takes it
// right-justified, padding its leftmost bits with zeros when it is wider than
// the text and dropping the leftmost characters when it is narrower, while an
// unpacked array of bytes takes it left-justified from the array's left bound:
// one of fixed size keeps its count, and a dynamic array or a queue holds as
// many elements as the text has characters (LRM 21.3.3, 5.9, 7.6). A string
// destination holds no NUL, so a zero character the text holds is dropped
// there, as it is from the string `$sformatf` returns, while an integral
// destination keeps it as the zero byte it is (LRM 6.16).
module Top;
  bit [31:0] wider_than_text;
  bit [15:0] narrower_than_text;
  bit [31:0] holding_a_zero;
  string text;
  string returned;
  byte letters[0:5];
  byte unsigned unsigned_letters[0:1];
  byte dynamic_letters[];
  byte queued_letters[$];

  initial begin
    $sformat(wider_than_text, "AB");
    $sformat(narrower_than_text, "ABC");
    $swrite(letters, "hi");
    $sformat(unsigned_letters, "ok");
    dynamic_letters = '{1, 2, 3, 4};
    $sformat(dynamic_letters, "%0d", 42);
    $swrite(queued_letters, "abc");
    $sformat(holding_a_zero, "%c%c", 8'h41, 8'h00);
    $sformat(text, "%c%c%c", 8'h41, 8'h00, 8'h42);
    returned = $sformatf("%c%c", 8'h00, 8'h43);
  end

  final begin
    if (wider_than_text !== 32'h0000_4142)
      $fatal(1, "a wider destination held %0h, expected 00004142",
             wider_than_text);
    if (narrower_than_text !== 16'h4243)
      $fatal(1, "a narrower destination held %0h, expected 4243",
             narrower_than_text);
    if (letters[0] !== 8'h68)
      $fatal(1, "the array's left bound held %0h, expected 68", letters[0]);
    if (letters[1] !== 8'h69)
      $fatal(1, "the next element held %0h, expected 69", letters[1]);
    if (letters[2] !== 0)
      $fatal(1, "the element past the text held %0h, expected 0", letters[2]);
    if (unsigned_letters[0] !== 8'h6f || unsigned_letters[1] !== 8'h6b)
      $fatal(1, "an array of unsigned bytes held %p, expected o and k",
             unsigned_letters);
    if (dynamic_letters.size() !== 2 || dynamic_letters[0] !== "4" ||
        dynamic_letters[1] !== "2")
      $fatal(1, "a dynamic array held %p, expected exactly 4 and 2",
             dynamic_letters);
    if (queued_letters.size() !== 3 || queued_letters[0] !== "a" ||
        queued_letters[2] !== "c")
      $fatal(1, "a queue held %p, expected a, b and c", queued_letters);
    if (holding_a_zero !== 32'h0000_4100)
      $fatal(1, "an integral destination held %0h, expected 4100",
             holding_a_zero);
    if (text != "AB" || text.len() !== 2)
      $fatal(1, "a string destination held %0d characters, expected A and B",
             text.len());
    if (returned != "C" || returned.len() !== 1)
      $fatal(1, "$sformatf returned %0d characters, expected C",
             returned.len());
    $display("All checks passed");
  end
endmodule
