// @argv: +BAD=12q4 +BADRATE=2.5q +NEG=-5 +XDIGIT=1x +WIDE=0123456789abcdef0123456789abcdef +BIG=18446744073709551617 +P%=7 +EMPTY= +TINY=1e-400 +HUGE=1e400
//
// What remains of a matching plusarg is converted whole. Characters illegal for
// the conversion write the value 'bx, which a two-state variable holds as 0
// and a real variable as 0.0 (LRM 21.6, 6.12.1). A value too large for the
// variable is truncated and a smaller one zero-padded, at any width, and a
// negative value counts as larger than the variable, so its two's complement
// is truncated to the variable's width. The numbers take the digits a number of
// their base may hold, an x digit among them. The plusarg string is the part of
// the first argument before its format, written as a $display format string is,
// so %% in it stands for one percent sign (LRM 21.2.1). Where no string
// remains, the variable takes a zero or an empty string, whatever the format,
// which leaves an unpacked array of bytes all zeros if its size is fixed and
// empty if not (LRM 5.9, 7.6).
// A real number past what a real holds is an infinity, and one nearer zero than
// any real is the real nearest it.
module Top;
  int matched;
  integer illegal_decimal;
  int two_state_illegal;
  integer illegal_for_decimal;
  real illegal_real;
  logic [7:0] narrow_negative;
  logic [15:0] wide_negative;
  logic [7:0] unknown_digit;
  logic [127:0] wide_hexadecimal;
  logic [127:0] wide_decimal;
  logic [63:0] truncated_decimal;
  int percent;
  string empty_text;
  real empty_real;
  int empty_number;
  byte empty_fixed_bytes[0:1];
  byte empty_dynamic_bytes[];
  real tiny;
  real huge;

  initial begin
    matched = 0;
    two_state_illegal = 9;
    illegal_real = 1.0;
    empty_text = "kept";
    empty_real = 1.0;
    empty_number = 5;
    empty_fixed_bytes = '{1, 2};
    empty_dynamic_bytes = '{1, 2};
    matched += $value$plusargs("BAD=%d", illegal_decimal);
    matched += $value$plusargs("BAD=%d", two_state_illegal);
    matched += $value$plusargs("BADRATE=%d", illegal_for_decimal);
    matched += $value$plusargs("BADRATE=%f", illegal_real);
    matched += $value$plusargs("NEG=%d", narrow_negative);
    matched += $value$plusargs("NEG=%d", wide_negative);
    matched += $value$plusargs("XDIGIT=%h", unknown_digit);
    matched += $value$plusargs("WIDE=%h", wide_hexadecimal);
    matched += $value$plusargs("BIG=%d", wide_decimal);
    matched += $value$plusargs("BIG=%d", truncated_decimal);
    matched += $value$plusargs("P%%=%d", percent);
    matched += $value$plusargs("EMPTY=%d", empty_text);
    matched += $value$plusargs("EMPTY=%s", empty_real);
    matched += $value$plusargs("EMPTY=%f", empty_number);
    matched += $value$plusargs("EMPTY=%s", empty_fixed_bytes);
    matched += $value$plusargs("EMPTY=%d", empty_dynamic_bytes);
    matched += $value$plusargs("TINY=%e", tiny);
    matched += $value$plusargs("HUGE=%e", huge);
  end

  final begin
    if (matched !== 18)
      $fatal(1, "eighteen calls matched %0d times, expected 18", matched);
    if (illegal_decimal !== 32'bx)
      $fatal(1, "illegal_decimal was %b, expected every bit unknown",
             illegal_decimal);
    if (two_state_illegal !== 0)
      $fatal(1, "two_state_illegal was %0d, expected 0", two_state_illegal);
    if (illegal_for_decimal !== 32'bx)
      $fatal(1, "illegal_for_decimal was %b, expected every bit unknown",
             illegal_for_decimal);
    if (illegal_real != 0.0)
      $fatal(1, "illegal_real was %f, expected 0", illegal_real);
    if (narrow_negative !== 8'hfb)
      $fatal(1, "narrow_negative was %h, expected fb", narrow_negative);
    if (wide_negative !== 16'hfffb)
      $fatal(1, "wide_negative was %h, expected fffb", wide_negative);
    if (unknown_digit !== 8'b0001xxxx)
      $fatal(1, "unknown_digit was %b, expected 0001xxxx", unknown_digit);
    if (wide_hexadecimal !== 128'h0123456789abcdef0123456789abcdef)
      $fatal(1, "wide_hexadecimal was %h", wide_hexadecimal);
    if (wide_decimal !== 128'h0000_0000_0000_0001_0000_0000_0000_0001)
      $fatal(1, "wide_decimal was %h, expected 2**64 + 1", wide_decimal);
    if (truncated_decimal !== 64'd1)
      $fatal(1, "truncated_decimal was %0d, expected 1", truncated_decimal);
    if (percent !== 7) $fatal(1, "percent was %0d, expected 7", percent);
    if (empty_text != "")
      $fatal(1, "empty_text was '%s', expected the empty string", empty_text);
    if (empty_real != 0.0)
      $fatal(1, "empty_real was %f, expected 0", empty_real);
    if (empty_number !== 0)
      $fatal(1, "empty_number was %0d, expected 0", empty_number);
    if (empty_fixed_bytes[0] !== 0 || empty_fixed_bytes[1] !== 0)
      $fatal(1, "empty_fixed_bytes were %p, expected zeros", empty_fixed_bytes);
    if (empty_dynamic_bytes.size() !== 0)
      $fatal(1, "empty_dynamic_bytes held %0d elements, expected none",
             empty_dynamic_bytes.size());
    if (tiny != 0.0) $fatal(1, "tiny was %g, expected 0", tiny);
    if (huge != huge * 2.0 || huge <= 0.0)
      $fatal(1, "huge was %g, expected an infinity", huge);
    $display("All checks passed");
  end
endmodule
