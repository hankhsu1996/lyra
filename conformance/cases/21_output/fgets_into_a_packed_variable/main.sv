// $fgets reads characters into a variable until the variable is filled, until a
// newline is read and transferred into it, or until end of file (LRM 21.3.4.2).
// A packed variable is filled by as many characters as it has whole bytes: a
// most significant partial byte is not used to determine the size. What was
// read is right-justified in it with zeros on its left (LRM 5.9), every
// character kept, a zero one included. What did not fit is left in the file for
// the next read. An unpacked array of bytes is filled by one character an
// element, the first at its left bound, as many as its declaration lets it hold.
module Top;
  int fd;

  logic [8*8-1:0] wide;
  logic [8*3-1:0] narrow;
  logic [8*3-1:0] rest;
  logic [8*2+4:0] partial;
  logic [8*2-1:0] after_partial;
  logic [3:0] no_whole_byte;
  logic [8*4-1:0] holding_a_zero;
  logic [8*2-1:0] at_end;
  struct packed {
    logic [7:0] tag;
    logic [15:0] text;
  } record;
  byte fixed[0:3];
  byte sized[];
  byte bounded[$:1];
  string after_bounded;

  int wide_count;
  int narrow_count;
  int rest_count;
  int partial_count;
  int after_partial_count;
  int no_whole_byte_count;
  int holding_a_zero_count;
  int at_end_count;
  int member_count;
  int fixed_count;
  int sized_count;
  int bounded_count;
  int after_bounded_count;

  initial begin
    fd = $fopen("packed.txt", "wb");
    $fwrite(fd, "hello\nabcde\n12345");
    $fclose(fd);

    fd = $fopen("packed.txt", "rb");
    wide_count = $fgets(wide, fd);
    narrow_count = $fgets(narrow, fd);
    rest_count = $fgets(rest, fd);
    no_whole_byte_count = $fgets(no_whole_byte, fd);
    partial_count = $fgets(partial, fd);
    after_partial_count = $fgets(after_partial, fd);
    record = 24'h7e0000;
    member_count = $fgets(record.text, fd);
    at_end_count = $fgets(at_end, fd);
    $fclose(fd);

    fd = $fopen("packed_zero.bin", "wb");
    $fwrite(fd, "a%cb\n", 8'h00);
    $fclose(fd);
    fd = $fopen("packed_zero.bin", "rb");
    holding_a_zero_count = $fgets(holding_a_zero, fd);
    $fclose(fd);

    fd = $fopen("packed.txt", "rb");
    fixed_count = $fgets(fixed, fd);
    sized_count = $fgets(sized, fd);
    bounded_count = $fgets(bounded, fd);
    after_bounded_count = $fgets(after_bounded, fd);
    $fclose(fd);
  end

  final begin
    if (wide_count !== 6 || wide !== 64'h0000_6865_6c6c_6f0a)
      $fatal(1, "a line shorter than the variable: count %0d, value %h",
             wide_count, wide);
    if (narrow_count !== 3 || narrow !== "abc")
      $fatal(1, "a line longer than the variable: count %0d, value %h",
             narrow_count, narrow);
    if (rest_count !== 3 || rest !== {"de", 8'h0a})
      $fatal(1, "the rest of that line: count %0d, value %h", rest_count, rest);
    if (no_whole_byte_count !== 0)
      $fatal(1, "a variable of no whole byte took %0d characters",
             no_whole_byte_count);
    if (partial_count !== 2 || partial !== {5'b0, "12"})
      $fatal(1, "a variable of two bytes and a part: count %0d, value %h",
             partial_count, partial);
    if (after_partial_count !== 2 || after_partial !== "34")
      $fatal(1, "the read after it: count %0d, value %h", after_partial_count,
             after_partial);
    if (member_count !== 1 || record !== 24'h7e0035)
      $fatal(1, "a member of a packed structure: count %0d, structure %h",
             member_count, record);
    if (at_end_count !== 0)
      $fatal(1, "a read at the end of the file counted %0d", at_end_count);
    if (holding_a_zero_count !== 4 || holding_a_zero !== 32'h6100_620a)
      $fatal(1, "a line holding a zero byte: count %0d, value %h",
             holding_a_zero_count, holding_a_zero);
    if (fixed_count !== 4 || string'(fixed) != "hell")
      $fatal(1, "an array of four bytes: count %0d, value %p", fixed_count,
             fixed);
    if (sized_count !== 2 || string'(sized) != "o\n")
      $fatal(1, "a dynamic array of bytes: count %0d, value %p", sized_count,
             sized);
    if (bounded_count !== 2 || string'(bounded) != "ab")
      $fatal(1, "a queue bounded at two bytes: count %0d, value %p",
             bounded_count, bounded);
    if (after_bounded_count !== 4 || after_bounded != "cde\n")
      $fatal(1, "the read after it: count %0d, value %s", after_bounded_count,
             after_bounded);
    $display("All checks passed");
  end
endmodule
