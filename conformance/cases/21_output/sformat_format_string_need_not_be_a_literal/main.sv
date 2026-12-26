// The format argument of $sformat is any expression of string, integral, or
// unpacked-array-of-byte type, and its content is read as the format string,
// so it need not be a literal whose value is known when the design is
// compiled. Supplying more arguments than the format has conversions is not
// fatal either: the surplus goes unused and execution continues
// (LRM 21.3.3). An argument is an expression the call evaluates once, whatever
// the format turns out to ask of it. The integer conversions read a packed
// structure or union as the integral value it is (LRM 21.2.1.1), and %p as its
// assignment pattern (LRM 21.2.1.6).
module Top;
  typedef struct packed {
    logic [3:0] high;
    logic [7:0] low;
  } pair_t;
  typedef union packed {
    bit [7:0]      whole;
    bit [1:0][3:0] halves;
  } view_t;

  pair_t pair;
  view_t view;
  string from_packed_aggregates;
  string from_a_packed_pattern;
  string packed_pattern;

  string format_text;
  byte format_bytes[0:3];
  int count;
  string name;
  int evaluations;

  string from_a_variable;
  string from_an_expression;
  string from_bytes;
  string with_a_string_argument;
  string with_surplus_arguments;
  string from_a_called_argument;

  function automatic int Counted();
    evaluations = evaluations + 1;
    return evaluations;
  endfunction

  initial begin
    count = 42;
    name = "lyra";
    evaluations = 0;

    format_text = "a=%0d";
    $sformat(from_a_variable, format_text, count);
    $sformat(from_an_expression, {"<", format_text, ">"}, count);

    format_text = "%s=%0d";
    $sformat(with_a_string_argument, format_text, name, count);

    format_bytes[0] = "h";
    format_bytes[1] = "=";
    format_bytes[2] = "%";
    format_bytes[3] = "h";
    $sformat(from_bytes, format_bytes, count);

    format_text = "only=%0d";
    $sformat(with_surplus_arguments, format_text, count, count);

    pair = 12'h241;
    view = 8'h42;
    format_text = "%0d %h %b %s";
    $sformat(from_packed_aggregates, format_text, pair, pair, view, view);
    format_text = "%p";
    $sformat(from_a_packed_pattern, format_text, pair);
    packed_pattern = $sformatf("%p", pair);

    format_text = "%0d";
    $sformat(from_a_called_argument, format_text, Counted());
  end

  final begin
    if (from_a_variable != "a=42")
      $fatal(1, "a format string held in a variable gave '%s', expected a=42",
             from_a_variable);
    if (from_an_expression != "<a=42>")
      $fatal(1, "a concatenated format gave '%s', expected <a=42>",
             from_an_expression);
    if (with_a_string_argument != "lyra=42")
      $fatal(1, "a string conversion gave '%s', expected lyra=42",
             with_a_string_argument);
    if (from_bytes != "h=0000002a")
      $fatal(1, "a byte-array format gave '%s', expected h=0000002a",
             from_bytes);
    if (with_surplus_arguments != "only=42")
      $fatal(1, "a surplus argument gave '%s', expected only=42",
             with_surplus_arguments);
    if (from_packed_aggregates != "577 241 01000010 B")
      $fatal(1, "packed aggregates gave '%s', expected '577 241 01000010 B'",
             from_packed_aggregates);
    if (from_a_packed_pattern != packed_pattern)
      $fatal(1, "a computed %%p gave '%s' where a literal one gives '%s'",
             from_a_packed_pattern, packed_pattern);
    if (evaluations != 1)
      $fatal(1, "an argument was evaluated %0d times, expected 1", evaluations);
    if (from_a_called_argument != "1")
      $fatal(1, "a called argument gave '%s', expected 1",
             from_a_called_argument);
    $display("All checks passed");
  end
endmodule
