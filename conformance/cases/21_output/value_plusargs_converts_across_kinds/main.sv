// @argv: +WORD=abcd +NUM=12 +HEXNUM=1f +RATE=2.5 +DOWN=-1.5 +TEXT=hi
//
// $value$plusargs converts what remains of a matching plusarg into the value
// its format names -- an integer, a real, or the text itself -- and stores that
// value in the variable given, whatever that variable's type (LRM 21.6). The
// store converts the value as the language converts one of its type to the
// variable's: a real assigned to an integral variable rounds to the nearest
// integer, half away from zero, and an integer assigned to a real becomes that
// number (LRM 6.12.1); text stored in an integral variable is right-justified,
// truncated or zero-filled on the left, and text stored in an unpacked array of
// bytes is left-justified: a fixed-size one keeps its count, the elements past
// the text's end taking their default, and a dynamic array or a queue holds as
// many elements as the text has characters (LRM 5.9, 6.16, 7.6). The format may
// be computed, so a run decides which conversion it makes.
module Top;
  int matched;
  logic [31:0] packed_text;
  logic [15:0] narrow_text;
  logic [47:0] wide_text;
  real from_decimal;
  real from_hexadecimal;
  int rounded_up;
  int rounded_down;
  logic [7:0] from_real;
  byte bytes[0:3];
  byte unsigned unsigned_bytes[0:2];
  byte dynamic_bytes[];
  byte queued_bytes[$];
  string format;
  string computed_text;
  real computed_rate;
  logic [31:0] computed_packed;

  initial begin
    matched = 0;
    bytes = '{1, 2, 3, 4};
    matched += $value$plusargs("WORD=%s", packed_text);
    matched += $value$plusargs("WORD=%s", narrow_text);
    matched += $value$plusargs("WORD=%s", wide_text);
    matched += $value$plusargs("NUM=%d", from_decimal);
    matched += $value$plusargs("HEXNUM=%h", from_hexadecimal);
    matched += $value$plusargs("RATE=%f", rounded_up);
    matched += $value$plusargs("DOWN=%e", rounded_down);
    matched += $value$plusargs("RATE=%g", from_real);
    matched += $value$plusargs("TEXT=%s", bytes);
    matched += $value$plusargs("TEXT=%s", unsigned_bytes);
    dynamic_bytes = '{7, 7, 7, 7, 7};
    matched += $value$plusargs("TEXT=%s", dynamic_bytes);
    matched += $value$plusargs("WORD=%s", queued_bytes);
    format = "NUM=%s";
    matched += $value$plusargs(format, computed_text);
    format = "RATE=%f";
    matched += $value$plusargs(format, computed_rate);
    format = "WORD=%s";
    matched += $value$plusargs(format, computed_packed);
  end

  final begin
    if (matched !== 15)
      $fatal(1, "fifteen calls matched %0d times, expected 15", matched);
    if (packed_text !== "abcd")
      $fatal(1, "packed_text was %s, expected abcd", packed_text);
    if (narrow_text !== "cd")
      $fatal(1, "narrow_text was %s, expected cd", narrow_text);
    if (wide_text !== 48'h0000_6162_6364)
      $fatal(1, "wide_text was %h, expected 000061626364", wide_text);
    if (from_decimal != 12.0)
      $fatal(1, "from_decimal was %f, expected 12", from_decimal);
    if (from_hexadecimal != 31.0)
      $fatal(1, "from_hexadecimal was %f, expected 31", from_hexadecimal);
    if (rounded_up !== 3)
      $fatal(1, "rounded_up was %0d, expected 3", rounded_up);
    if (rounded_down !== -2)
      $fatal(1, "rounded_down was %0d, expected -2", rounded_down);
    if (from_real !== 8'd3)
      $fatal(1, "from_real was %0d, expected 3", from_real);
    if (bytes[0] !== "h" || bytes[1] !== "i" || bytes[2] !== 0 ||
        bytes[3] !== 0)
      $fatal(1, "bytes were %p, expected the characters h and i then zeros",
             bytes);
    if (unsigned_bytes[0] !== 8'h68 || unsigned_bytes[1] !== 8'h69 ||
        unsigned_bytes[2] !== 0)
      $fatal(1, "unsigned_bytes were %p, expected h, i then a zero",
             unsigned_bytes);
    if (dynamic_bytes.size() !== 2 || dynamic_bytes[0] !== "h" ||
        dynamic_bytes[1] !== "i")
      $fatal(1, "dynamic_bytes were %p, expected exactly h and i",
             dynamic_bytes);
    if (queued_bytes.size() !== 4 || queued_bytes[0] !== "a" ||
        queued_bytes[3] !== "d")
      $fatal(1, "queued_bytes were %p, expected a, b, c and d", queued_bytes);
    if (computed_text != "12")
      $fatal(1, "computed_text was %s, expected 12", computed_text);
    if (computed_rate != 2.5)
      $fatal(1, "computed_rate was %f, expected 2.5", computed_rate);
    if (computed_packed !== "abcd")
      $fatal(1, "computed_packed was %s, expected abcd", computed_packed);
    $display("All checks passed");
  end
endmodule
