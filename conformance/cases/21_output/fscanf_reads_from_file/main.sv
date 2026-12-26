// $fscanf reads from the file a descriptor names, interpreting what it reads
// by the same conversion specifications $sscanf uses, and returns the number of
// items it matched and assigned -- EOF when the input ends before any of them.
// When a conversion stops on a conflicting input character, that character is
// left unread in the stream, so the next read entry sees it. A %s conversion
// reads into a queue of bytes one element per character (LRM 21.3.4.3, 7.6). A
// zero byte in a file is a character like any other there, which a string
// destination drops (LRM 6.16) and a queue of bytes keeps (LRM 5.9), and one
// written in a literal control string is an ordinary character, which matches
// the next character of the file.
module Top;
  int fd;

  int across_a_matched_zero;
  int before_the_zero;
  int after_the_zero;
  int at_an_unmatched_zero;
  int unreached_by_zero;

  int across_codes;
  int decimal;
  logic [15:0] hexadecimal;
  string word;
  byte letters[$];

  int at_end;
  int untouched_by_end;

  int partial;
  int matched_value;
  int unreached_value;

  int up_to_literal;
  int before_literal;
  int unreached_by_literal;
  int leftover;

  int across_a_zero;
  string word_holding_a_zero;
  string zero_letter;
  int bytes_across_a_zero;
  byte bytes_holding_a_zero[$];
  byte zero_byte[$];

  initial begin
    fd = $fopen("scan.txt", "w");
    $fwrite(fd, "42 dead hello abc");
    $fclose(fd);
    fd = $fopen("scan.txt", "r");
    across_codes =
        $fscanf(fd, "%d %h %s %s", decimal, hexadecimal, word, letters);
    $fclose(fd);

    fd = $fopen("empty.txt", "w");
    $fclose(fd);
    untouched_by_end = 99;
    fd = $fopen("empty.txt", "r");
    at_end = $fscanf(fd, "%d", untouched_by_end);
    $fclose(fd);

    fd = $fopen("partial.txt", "w");
    $fwrite(fd, "12 abc");
    $fclose(fd);
    unreached_value = 99;
    fd = $fopen("partial.txt", "r");
    partial = $fscanf(fd, "%d %d", matched_value, unreached_value);
    $fclose(fd);

    fd = $fopen("literal.txt", "w");
    $fwrite(fd, "12x34");
    $fclose(fd);
    fd = $fopen("literal.txt", "r");
    up_to_literal = $fscanf(fd, "%d:%d", before_literal,
                            unreached_by_literal);
    leftover = $fgetc(fd);
    $fclose(fd);

    fd = $fopen("between.bin", "wb");
    $fwrite(fd, "1%c2 34", 8'h00);
    $fclose(fd);
    fd = $fopen("between.bin", "rb");
    across_a_matched_zero =
        $fscanf(fd, "%d\0%d", before_the_zero, after_the_zero);
    at_an_unmatched_zero = $fscanf(fd, " \0%d", unreached_by_zero);
    $fclose(fd);

    fd = $fopen("zero.bin", "wb");
    $fwrite(fd, "A%cB %c", 8'h00, 8'h00);
    $fclose(fd);
    fd = $fopen("zero.bin", "rb");
    across_a_zero = $fscanf(fd, "%s %c", word_holding_a_zero, zero_letter);
    $fclose(fd);
    fd = $fopen("zero.bin", "rb");
    bytes_across_a_zero =
        $fscanf(fd, "%s %c", bytes_holding_a_zero, zero_byte);
    $fclose(fd);
  end

  final begin
    if (across_codes !== 4)
      $fatal(1, "four conversions from a file returned %0d, expected 4",
             across_codes);
    if (decimal !== 42)
      $fatal(1, "the decimal value was %0d, expected 42", decimal);
    if (hexadecimal !== 16'hdead)
      $fatal(1, "the hexadecimal value was %h, expected dead", hexadecimal);
    if (word != "hello")
      $fatal(1, "the word was '%s', expected 'hello'", word);
    if (letters.size() !== 3 || letters[0] !== "a" || letters[2] !== "c")
      $fatal(1, "the queue of bytes held %p, expected a, b and c", letters);

    if (at_end !== -1)
      $fatal(1, "an empty file returned %0d, expected -1", at_end);
    if (untouched_by_end !== 99)
      $fatal(1, "the output after an empty file was %0d, expected 99",
             untouched_by_end);

    if (partial !== 1)
      $fatal(1, "one of two conversions matching returned %0d, expected 1",
             partial);
    if (matched_value !== 12)
      $fatal(1, "the matched value was %0d, expected 12", matched_value);

    if (up_to_literal !== 1)
      $fatal(1, "an unmatched literal returned %0d, expected 1",
             up_to_literal);
    if (before_literal !== 12)
      $fatal(1, "the value before the literal was %0d, expected 12",
             before_literal);
    if (leftover !== 120)
      $fatal(1, "the byte left unread was %0d, expected 120", leftover);

    if (across_a_matched_zero !== 2 || before_the_zero !== 1 ||
        after_the_zero !== 2)
      $fatal(1, "a matched zero character gave %0d items, %0d and %0d, %s",
             across_a_matched_zero, before_the_zero, after_the_zero,
             "expected 2 items, 1 and 2");
    if (at_an_unmatched_zero !== 0)
      $fatal(1, "a zero character the file does not hold gave %0d, expected 0",
             at_an_unmatched_zero);
    if (across_a_zero !== 2)
      $fatal(1, "two conversions across zero bytes returned %0d, expected 2",
             across_a_zero);
    if (word_holding_a_zero != "AB" || word_holding_a_zero.len() !== 2)
      $fatal(1, "a word holding a zero byte read as %0d characters, expected 2",
             word_holding_a_zero.len());
    if (zero_letter.len() !== 0)
      $fatal(1, "a zero byte read by %%c into a string left %0d characters",
             zero_letter.len());
    if (bytes_across_a_zero !== 2)
      $fatal(1, "two conversions into bytes returned %0d, expected 2",
             bytes_across_a_zero);
    if (bytes_holding_a_zero.size() !== 3 || bytes_holding_a_zero[0] !== "A" ||
        bytes_holding_a_zero[1] !== 0 || bytes_holding_a_zero[2] !== "B")
      $fatal(1, "a word read into bytes held %p, expected A, a zero byte and B",
             bytes_holding_a_zero);
    if (zero_byte.size() !== 1 || zero_byte[0] !== 0)
      $fatal(1, "a zero byte read by %%c into bytes held %p, expected one zero",
             zero_byte);
    $display("All checks passed");
  end
endmodule
