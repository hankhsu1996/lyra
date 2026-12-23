// An open array of a basic integer type holds each element as an individual
// value of its type crosses, the C type Table H.1 gives it, and an enumeration
// as its base type does (LRM Annex H.7.3, H.7.4). The elements lie in natural
// order, the lowest index first, so the foreign side indexes the whole array
// as a C array or asks for one element's address, which is always answered
// for such a type (Annex H.12.4, H.12.7). It holds for an array of any size,
// however the actual is sized, and in each direction.
module Top;
  typedef enum {
    INT_0, INT_1, INT_2, INT_3, INT_4, INT_5, INT_6, INT_7, INT_8, INT_9
  } int_enum_t;
  typedef enum byte unsigned {
    BYTE_0 = 200, BYTE_1, BYTE_2, BYTE_3, BYTE_4, BYTE_5, BYTE_6,
    BYTE_100 = 100, BYTE_101, BYTE_102
  } byte_enum_t;

  import "DPI-C" function int bytes(
      input byte a[], output byte halves[], inout byte counted[]);
  import "DPI-C" function int unsigned_bytes(
      input byte unsigned a[], output byte unsigned halves[],
      inout byte unsigned counted[]);
  import "DPI-C" function int shorts(
      input shortint a[], output shortint halves[], inout shortint counted[]);
  import "DPI-C" function int unsigned_shorts(
      input shortint unsigned a[], output shortint unsigned halves[],
      inout shortint unsigned counted[]);
  import "DPI-C" function int ints(
      input int a[], output int halves[], inout int counted[]);
  import "DPI-C" function int unsigned_ints(
      input int unsigned a[], output int unsigned halves[],
      inout int unsigned counted[]);
  import "DPI-C" function int longs(
      input longint a[], output longint halves[], inout longint counted[]);
  import "DPI-C" function int unsigned_longs(
      input longint unsigned a[], output longint unsigned halves[],
      inout longint unsigned counted[]);
  import "DPI-C" function int int_enums(
      input int_enum_t a[], output int_enum_t halves[],
      inout int_enum_t counted[]);
  import "DPI-C" function int byte_enums(
      input byte_enum_t a[], output byte_enum_t halves[],
      inout byte_enum_t counted[]);
  import "DPI-C" function int sum_of(input int a[]);
  import "DPI-C" function int widened(
      input shortint m[][], output longint w[][]);

  // The foreign side halves each element of the first array into the second,
  // so a value taken at another width or sign changes, and adds to each element
  // of the third its position counted from 1. It answers 1 where the whole
  // array and each element are where the C type puts them.
`define CHECK_TYPE(T, FN, LOW, MIDDLE, HIGH, HALF_LOW, HALF_MIDDLE, HALF_HIGH) \
  begin \
    automatic T a[3:1] = '{HIGH, MIDDLE, LOW}; \
    automatic T halves[] = '{LOW, LOW, LOW}; \
    automatic T counted[1:3] = '{LOW, LOW, LOW}; \
    automatic int placed = FN(a, halves, counted); \
    if (placed !== 1) $fatal(1, `"FN: the elements are not laid out as C's`"); \
    if (halves.size() !== 3 || halves[0] !== HALF_LOW || \
        halves[1] !== HALF_MIDDLE || halves[2] !== HALF_HIGH) \
      $fatal(1, `"FN: halves is %p`", halves); \
    if (counted[1] !== T'(LOW + 1) || counted[2] !== T'(LOW + 2) || \
        counted[3] !== T'(LOW + 3)) \
      $fatal(1, `"FN: counted is %p`", counted); \
  end

  initial begin
    `CHECK_TYPE(byte, bytes, -8'sd128, 8'sd6, 8'sd126, -8'sd64, 8'sd3, 8'sd63)
    `CHECK_TYPE(byte unsigned, unsigned_bytes, 8'd128, 8'd6, 8'd254, 8'd64,
                8'd3, 8'd127)
    `CHECK_TYPE(shortint, shorts, -16'sd32768, 16'sd514, 16'sd32766,
                -16'sd16384, 16'sd257, 16'sd16383)
    `CHECK_TYPE(shortint unsigned, unsigned_shorts, 16'd32768, 16'd514,
                16'd65534, 16'd16384, 16'd257, 16'd32767)
    `CHECK_TYPE(int, ints, -32'sd2147483648, 32'sd131074, 32'sd2147483646,
                -32'sd1073741824, 32'sd65537, 32'sd1073741823)
    `CHECK_TYPE(int unsigned, unsigned_ints, 32'd2147483648, 32'd131074,
                32'd4294967294, 32'd1073741824, 32'd65537, 32'd2147483647)
    `CHECK_TYPE(longint, longs, -64'sd9223372036854775808, 64'sd8589934594,
                64'sd9223372036854775806, -64'sd4611686018427387904,
                64'sd4294967297, 64'sd4611686018427387903)
    `CHECK_TYPE(longint unsigned, unsigned_longs, 64'd9223372036854775808,
                64'd8589934594, 64'd18446744073709551614,
                64'd4611686018427387904, 64'd4294967297,
                64'd9223372036854775807)
    `CHECK_TYPE(int_enum_t, int_enums, INT_4, INT_6, INT_8, INT_2, INT_3, INT_4)
    `CHECK_TYPE(byte_enum_t, byte_enums, BYTE_0, BYTE_2, BYTE_4, BYTE_100,
                BYTE_101, BYTE_102)

    begin
      automatic int none[];
      automatic int some[] = '{40, 2};
      if (sum_of(some) !== 42)
        $fatal(1, "the sum of two elements was %0d, expected 42", sum_of(some));
      if (sum_of(none) !== 0)
        $fatal(1, "the sum of no elements was %0d, expected 0", sum_of(none));
    end

    begin
      automatic shortint m[2:1][-1:1];
      automatic longint w[][];
      automatic int placed;
      foreach (m[i, j]) m[i][j] = shortint'(-1000 * i + j);
      w = new[2];
      foreach (w[i]) w[i] = new[3];
      placed = widened(m, w);
      if (placed !== 1) $fatal(1, "an array of arrays is not laid out as C's");
      foreach (w[i, j])
        if (w[i][j] !== longint'(-1000 * (i + 1) + (j - 1)))
          $fatal(1, "w[%0d][%0d] is %0d", i, j, w[i][j]);
    end
    $display("All checks passed");
  end
endmodule
