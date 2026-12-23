// The functions copying an element of an open array to and from canonical
// form are meant for packed elements (LRM Annex H.12.5), and the ones reading
// and writing a scalar for a one-bit element (H.12.6). An element of a basic
// integer type is neither, and the standard does not say what they do with
// one. Such a type matches a packed array of its width and is selected from as
// if it were one (LRM 7.4.1), so Lyra answers as for that packed array: the
// copies move the element's value, a longint's in two groups, and the scalar
// functions its bit 0. This case holds Lyra to that, and to the same answer of
// a one-bit element copied in canonical form.
module Top;
  typedef enum byte {LOW = 3, HIGH = 6} level_t;

  import "DPI-C" function int byte_groups(inout byte a[]);
  import "DPI-C" function int short_groups(inout shortint a[]);
  import "DPI-C" function int int_groups(inout int a[]);
  import "DPI-C" function int long_groups(inout longint a[]);
  import "DPI-C" function int enum_groups(inout level_t a[]);
  import "DPI-C" function int bit_groups(inout bit a[]);
  import "DPI-C" function int logic_groups(inout logic a[]);

  byte bytes[2] = '{8'sh12, -8'sd2};
  shortint shorts[2] = '{16'sh1234, -16'sd2};
  int ints[2] = '{32'sh12345678, -32'sd2};
  longint longs[2] = '{64'sh123456789ABCDEF0, -64'sd2};
  level_t levels[2] = '{LOW, HIGH};
  bit bits[2] = '{1'b1, 1'b0};
  logic logics[4] = '{1'b0, 1'b1, 1'bz, 1'bx};

  initial begin
    // The foreign side checks each element against the groups its value
    // takes, then writes the elements back in each other's place.
    if (byte_groups(bytes) !== 1) $fatal(1, "a byte's group is another value");
    if (short_groups(shorts) !== 1) $fatal(1, "a shortint's group is another value");
    if (int_groups(ints) !== 1) $fatal(1, "an int's group is another value");
    if (long_groups(longs) !== 1) $fatal(1, "a longint's groups are another value");
    if (enum_groups(levels) !== 1) $fatal(1, "an enumeration's group is another value");
    if (bit_groups(bits) !== 1) $fatal(1, "a bit's group is another value");
    if (logic_groups(logics) !== 1) $fatal(1, "a logic's group is another value");

    if (bytes[0] !== -8'sd2 || bytes[1] !== 8'sh13)
      $fatal(1, "bytes is %p", bytes);
    if (shorts[0] !== -16'sd2 || shorts[1] !== 16'sh1235)
      $fatal(1, "shorts is %p", shorts);
    if (ints[0] !== -32'sd2 || ints[1] !== 32'sh12345679)
      $fatal(1, "ints is %p", ints);
    if (longs[0] !== -64'sd2 || longs[1] !== 64'sh123456789ABCDEF1)
      $fatal(1, "longs is %p", longs);
    if (levels[0] !== HIGH || levels[1] !== LOW)
      $fatal(1, "levels is %p", levels);
    if (bits[0] !== 1'b0 || bits[1] !== 1'b1) $fatal(1, "bits is %p", bits);
    if (logics[0] !== 1'bx || logics[1] !== 1'bz || logics[2] !== 1'b1 ||
        logics[3] !== 1'b0)
      $fatal(1, "logics is %p", logics);
    $display("All checks passed");
  end
endmodule
