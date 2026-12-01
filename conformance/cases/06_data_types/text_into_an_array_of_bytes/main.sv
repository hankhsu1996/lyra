// Text assigned to an unpacked array of bytes lands left-justified: the first
// character at the array's left bound, the rest toward its right bound (LRM
// 5.9). An array of fixed size keeps its count, so an element past the end of
// the text keeps the element type's default and characters beyond its last
// element are dropped, while a dynamic array or a queue is resized to hold one
// element per character (LRM 7.6). A string literal is a packed constant, not a
// string value, so its bytes arrive whole: a "\0" among them is a byte like any
// other, and the empty literal is the one byte "\0" (LRM 11.10.3), where a
// string value would have dropped each (LRM 6.16). A string variable gives its
// characters. Wherever a value is assigned the same holds -- an initializer, a
// nonblocking assignment, an argument, a value returned, a member of a pattern,
// a class property -- and so does a cast to the array's type, which follows the
// rules of assigning a string literal (LRM 5.9, 6.24.1). A value whose width is
// not a whole number of bytes reads as if zero-filled on the left to one (LRM
// 6.16).
module Top;
  typedef byte bytes_t[];
  typedef byte bytes_queue_t[$];
  typedef byte four_bytes_t[0:3];
  typedef byte two_bytes_t[0:1];
  typedef struct {bytes_t text;} holder_t;

  class Holder;
    bytes_t text = "cl";
  endclass

  parameter TEXT_PARAMETER = "pq";
  localparam byte CONSTANT_WITH_NUL[0:3] = "a\000b";

  byte exact[0:3];
  byte shorter[0:5];
  byte longer[0:1];
  byte descending[3:0];
  byte with_nul[0:3];
  byte unsigned unsigned_fixed[0:1];

  bytes_t declared = "hi";
  byte queue_declared[$] = "hey";
  byte unsigned unsigned_dynamic[] = "h\377";
  bytes_t dynamic_with_nul;
  bytes_t from_empty_literal;
  bytes_t from_string;
  bytes_t from_empty_string;
  byte fixed_from_string[0:2];
  byte queue_from_string[$];
  bytes_t from_parameter;
  bytes_t from_conditional;
  bytes_t from_replication;
  bytes_t from_odd_width;
  bytes_t nonblocking;
  bytes_t returned;
  holder_t holder = '{text: "st"};
  bytes_t nested[] = '{"ab", "c"};
  Holder object;
  four_bytes_t cast_padded;
  two_bytes_t cast_truncated;
  bytes_t cast_dynamic;
  bytes_queue_t cast_queue;
  int argument_size;

  function automatic int size_of(bytes_t bytes);
    return bytes.size();
  endfunction

  function automatic bytes_t made();
    return "mno";
  endfunction

  initial begin
    string text;
    string empty;
    automatic bytes_t local_declared = "loc";

    exact = "abcd";
    shorter = "abcd";
    longer = "abcd";
    descending = "abcd";
    with_nul = "a\000b";
    unsigned_fixed = "\377a";

    dynamic_with_nul = '{9, 9, 9, 9, 9};
    dynamic_with_nul = "a\000b";
    from_empty_literal = "";
    text = "xy";
    empty = "";
    from_string = text;
    from_empty_string = '{9};
    from_empty_string = empty;
    fixed_from_string = text;
    queue_from_string = text;
    from_parameter = TEXT_PARAMETER;
    from_conditional = text.len() > 5 ? "ab" : "cd";
    from_replication = {2{"ab"}};
    from_odd_width = "a" + 12'h100;
    nonblocking <= "nb";
    returned = made();
    argument_size = size_of("four");
    object = new;
    cast_padded = four_bytes_t'("hi");
    cast_truncated = two_bytes_t'("hello");
    cast_dynamic = bytes_t'(text);
    cast_queue = bytes_queue_t'("rs");
    #1;

    // Of the same length: every character lands.
    if (exact[0] !== 8'h61 || exact[3] !== 8'h64)
      $fatal(1, "exact was %p, expected a, b, c and d", exact);

    // Wider than the literal: the elements past it keep the byte default.
    if (shorter[3] !== 8'h64 || shorter[4] !== 8'h00 || shorter[5] !== 8'h00)
      $fatal(1, "shorter was %p, expected a to d then zeros", shorter);

    // Narrower than the literal: the leading characters land and the rest are
    // dropped, which is what makes this left justification rather than right.
    if (longer[0] !== 8'h61 || longer[1] !== 8'h62)
      $fatal(1, "longer was %p, expected a and b", longer);

    // The left bound is where the first character lands whichever way the
    // declared range runs.
    if (descending[3] !== 8'h61 || descending[0] !== 8'h64)
      $fatal(1, "descending was %p, expected a at its left bound", descending);

    // A "\0" among the literal's bytes occupies its element like any other
    // byte, so the character after it keeps its position.
    if (with_nul[0] !== 8'h61 || with_nul[1] !== 8'h00 || with_nul[2] !== 8'h62)
      $fatal(1, "with_nul was %p, expected a, a zero, then b", with_nul);
    if (CONSTANT_WITH_NUL[0] !== 8'h61 || CONSTANT_WITH_NUL[1] !== 8'h00 ||
        CONSTANT_WITH_NUL[2] !== 8'h62 || CONSTANT_WITH_NUL[3] !== 8'h00)
      $fatal(1, "the constant was %p, expected a, a zero, b and a zero",
             CONSTANT_WITH_NUL);

    // An array of unsigned bytes takes the same characters.
    if (unsigned_fixed[0] !== 8'hff || unsigned_fixed[1] !== 8'h61)
      $fatal(1, "unsigned_fixed was %p, expected ff and 61", unsigned_fixed);
    if (unsigned_dynamic.size() !== 2 || unsigned_dynamic[1] !== 8'hff)
      $fatal(1, "unsigned_dynamic was %p, expected 68 and ff",
             unsigned_dynamic);

    // A dynamic array or a queue holds one element per character.
    if (declared.size() !== 2 || declared[0] !== "h" || declared[1] !== "i")
      $fatal(1, "declared was %p, expected exactly h and i", declared);
    if (queue_declared.size() !== 3 || queue_declared[2] !== "y")
      $fatal(1, "queue_declared was %p, expected h, e and y", queue_declared);
    if (local_declared.size() !== 3 || local_declared[0] !== "l")
      $fatal(1, "local_declared was %p, expected l, o and c", local_declared);
    if (dynamic_with_nul.size() !== 3 || dynamic_with_nul[1] !== 8'h00 ||
        dynamic_with_nul[2] !== "b")
      $fatal(1, "dynamic_with_nul was %p, expected a, a zero, then b",
             dynamic_with_nul);
    if (from_empty_literal.size() !== 1 || from_empty_literal[0] !== 8'h00)
      $fatal(1, "the empty literal gave %p, expected the one byte 0",
             from_empty_literal);

    // A string variable gives its characters, and an empty one none.
    if (from_string.size() !== 2 || from_string[0] !== "x" ||
        from_string[1] !== "y")
      $fatal(1, "from_string was %p, expected exactly x and y", from_string);
    if (from_empty_string.size() !== 0)
      $fatal(1, "from_empty_string held %0d elements, expected none",
             from_empty_string.size());
    if (fixed_from_string[0] !== "x" || fixed_from_string[1] !== "y" ||
        fixed_from_string[2] !== 8'h00)
      $fatal(1, "fixed_from_string was %p, expected x, y then a zero",
             fixed_from_string);
    if (queue_from_string.size() !== 2 || queue_from_string[1] !== "y")
      $fatal(1, "queue_from_string was %p, expected x and y",
             queue_from_string);

    // Text a parameter holds, or an operator over literals answers, is text.
    if (from_parameter.size() !== 2 || from_parameter[0] !== "p")
      $fatal(1, "from_parameter was %p, expected p and q", from_parameter);
    if (from_conditional.size() !== 2 || from_conditional[0] !== "c")
      $fatal(1, "from_conditional was %p, expected c and d", from_conditional);
    if (from_replication.size() !== 4 || from_replication[2] !== "a")
      $fatal(1, "from_replication was %p, expected a, b, a and b",
             from_replication);
    if (from_odd_width.size() !== 2 || from_odd_width[0] !== 8'h01 ||
        from_odd_width[1] !== 8'h61)
      $fatal(1, "from_odd_width was %p, expected 01 and 61", from_odd_width);

    // Every context that assigns a value converts it alike.
    if (nonblocking.size() !== 2 || nonblocking[1] !== "b")
      $fatal(1, "nonblocking was %p, expected n and b", nonblocking);
    if (returned.size() !== 3 || returned[2] !== "o")
      $fatal(1, "returned was %p, expected m, n and o", returned);
    if (argument_size !== 4)
      $fatal(1, "the argument held %0d elements, expected 4", argument_size);
    if (holder.text.size() !== 2 || holder.text[0] !== "s")
      $fatal(1, "the member was %p, expected s and t", holder.text);
    if (nested[0].size() !== 2 || nested[1].size() !== 1 || nested[1][0] !== "c")
      $fatal(1, "nested was %p, expected ab and c", nested);
    if (object.text.size() !== 2 || object.text[1] !== "l")
      $fatal(1, "the property was %p, expected c and l", object.text);

    // A cast follows the rules of assigning the literal.
    if (cast_padded[0] !== "h" || cast_padded[1] !== "i" ||
        cast_padded[2] !== 8'h00 || cast_padded[3] !== 8'h00)
      $fatal(1, "cast_padded was %p, expected h, i then zeros", cast_padded);
    if (cast_truncated[0] !== "h" || cast_truncated[1] !== "e")
      $fatal(1, "cast_truncated was %p, expected h and e", cast_truncated);
    if (cast_dynamic.size() !== 2 || cast_dynamic[0] !== "x")
      $fatal(1, "cast_dynamic was %p, expected x and y", cast_dynamic);
    if (cast_queue.size() !== 2 || cast_queue[1] !== "s")
      $fatal(1, "cast_queue was %p, expected r and s", cast_queue);

    $display("All checks passed");
  end
endmodule
