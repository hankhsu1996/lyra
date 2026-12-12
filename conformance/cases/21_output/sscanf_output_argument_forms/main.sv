// A conversion places its result in the variable the corresponding argument
// specifies, and that argument is a variable in whatever form the language
// writes one -- an element of a fixed or a dynamic array, a part-select of a
// packed value, a member of a structure, or a concatenation of variables,
// whose members take the bits of the result, the first member most significant
// (LRM 21.3.4.3, 11.4.12). A %s conversion also reads into an unpacked array of
// bytes of any kind: one exactly as long as the text holds its characters from
// the left, and a dynamic array or a queue as many elements as the text has
// characters (LRM 5.9, 7.6). An integral variable takes the text as an
// assignment of it would, right-justified, a narrower one keeping its last
// characters (LRM 21.3.4.3, 5.9).
module Top;
  typedef struct packed {
    int a;
    int b;
  } pair;

  int elements[3];
  int dynamic_elements[];
  bit [15:0] packed_value;
  pair members;

  int into_elements;
  int into_dynamic;
  int into_part_select;
  int into_members;

  logic [3:0] joined_high, joined_low;
  int into_concatenation;

  byte unsigned unsigned_word[0:1];
  byte dynamic_word[];
  byte queued_word[$];
  int into_byte_arrays;

  logic [8*4:1] text_register;
  bit [15:0] narrow_register;
  int into_registers;

  initial begin
    dynamic_elements = new[2];
    packed_value = 16'h0000;

    into_elements = $sscanf("10 20", "%d %d", elements[0], elements[1]);
    into_dynamic = $sscanf("30 40", "%d %d", dynamic_elements[0],
                           dynamic_elements[1]);
    into_part_select = $sscanf("ab", "%h", packed_value[7:0]);
    into_members = $sscanf("99 77", "%d %d", members.a, members.b);
    joined_high = 4'h0;
    joined_low = 4'h0;
    into_concatenation = $sscanf("c6", "%h", {joined_high, joined_low});
    dynamic_word = '{1, 2, 3, 4, 5};
    into_byte_arrays = $sscanf("cd efg hij", "%s %s %s", unsigned_word,
                               dynamic_word, queued_word);
    into_registers =
        $sscanf("ab wxyz", "%s %s", text_register, narrow_register);
  end

  final begin
    if (into_elements !== 2)
      $fatal(1, "writing two array elements returned %0d, expected 2",
             into_elements);
    if (elements[0] !== 10 || elements[1] !== 20)
      $fatal(1, "the array elements were %0d and %0d, expected 10 and 20",
             elements[0], elements[1]);

    if (into_dynamic !== 2)
      $fatal(1, "writing two dynamic elements returned %0d, expected 2",
             into_dynamic);
    if (dynamic_elements[0] !== 30 || dynamic_elements[1] !== 40)
      $fatal(1, "the dynamic elements were %0d and %0d, expected 30 and 40",
             dynamic_elements[0], dynamic_elements[1]);

    if (into_part_select !== 1)
      $fatal(1, "writing a part-select returned %0d, expected 1",
             into_part_select);
    if (packed_value !== 16'h00ab)
      $fatal(1, "the packed value was %h, expected 00ab", packed_value);

    if (into_members !== 2)
      $fatal(1, "writing two structure members returned %0d, expected 2",
             into_members);
    if (members.a !== 99 || members.b !== 77)
      $fatal(1, "the members were %0d and %0d, expected 99 and 77",
             members.a, members.b);

    if (into_concatenation !== 1)
      $fatal(1, "writing a concatenation returned %0d, expected 1",
             into_concatenation);
    if (joined_high !== 4'hc || joined_low !== 4'h6)
      $fatal(1, "the concatenation's members were %h and %h, expected c and 6",
             joined_high, joined_low);

    if (into_byte_arrays !== 3)
      $fatal(1, "reading text into three byte arrays returned %0d, expected 3",
             into_byte_arrays);
    if (unsigned_word[0] !== 8'h63 || unsigned_word[1] !== 8'h64)
      $fatal(1, "the array of unsigned bytes held %p, expected c and d",
             unsigned_word);
    if (dynamic_word.size() !== 3 || dynamic_word[0] !== "e" ||
        dynamic_word[2] !== "g")
      $fatal(1, "the dynamic array held %p, expected e, f and g", dynamic_word);
    if (queued_word.size() !== 3 || queued_word[0] !== "h" ||
        queued_word[2] !== "j")
      $fatal(1, "the queue held %p, expected h, i and j", queued_word);

    if (into_registers !== 2)
      $fatal(1, "reading text into two registers returned %0d, expected 2",
             into_registers);
    if (text_register !== 32'h0000_6162)
      $fatal(1, "the register held %h, expected 00006162", text_register);
    if (narrow_register !== 16'h797a)
      $fatal(1, "the narrow register held %h, expected 797a",
             narrow_register);
    $display("All checks passed");
  end
endmodule
