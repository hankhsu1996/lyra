// A small value is an input passed by value, an output or an inout passed by a
// pointer to its C type, and a result returned by value (LRM Annex H.8.7,
// H.8.8, H.8.9), whichever of the types of Table H.1 it has. Each call below
// takes one type in all four positions, at values near the ends of its range,
// so a type taken at another width or another signedness answers differently.
// An integer type declared unsigned keeps its top bit as a value bit and is
// the unsigned C type (LRM 6.11.3, Annex H.7.4). The foreign side checks what
// arrived.
module Top;
  import "DPI-C" function byte pass_byte(
      input byte i, output byte o, inout byte io);
  import "DPI-C" function byte unsigned pass_byte_unsigned(
      input byte unsigned i, output byte unsigned o, inout byte unsigned io);
  import "DPI-C" function shortint pass_shortint(
      input shortint i, output shortint o, inout shortint io);
  import "DPI-C" function shortint unsigned pass_shortint_unsigned(
      input shortint unsigned i, output shortint unsigned o,
      inout shortint unsigned io);
  import "DPI-C" function int pass_int(input int i, output int o, inout int io);
  import "DPI-C" function int unsigned pass_int_unsigned(
      input int unsigned i, output int unsigned o, inout int unsigned io);
  import "DPI-C" function longint pass_longint(
      input longint i, output longint o, inout longint io);
  import "DPI-C" function longint unsigned pass_longint_unsigned(
      input longint unsigned i, output longint unsigned o,
      inout longint unsigned io);
  import "DPI-C" function real pass_real(
      input real i, output real o, inout real io);
  import "DPI-C" function shortreal pass_shortreal(
      input shortreal i, output shortreal o, inout shortreal io);
  import "DPI-C" function bit pass_bit(input bit i, output bit o, inout bit io);
  import "DPI-C" function logic pass_logic(
      input logic i, output logic o, inout logic io);
  import "DPI-C" function chandle pass_chandle(
      input chandle i, output chandle o, inout chandle io);
  import "DPI-C" function int which_cells(
      input chandle a, input chandle b, input chandle c);
  // More arguments than a calling convention passes in registers, integers and
  // reals mixed.
  import "DPI-C" function longint sum_mixed(
      input byte a, input real b, input shortint c, input shortreal d,
      input int e, input longint f, input bit g, input logic h,
      input string s, input int j, input int k);
  import "DPI-C" function int first_failure();

  byte byte_result, byte_out, byte_inout;
  byte unsigned ubyte_result, ubyte_out, ubyte_inout;
  shortint short_result, short_out, short_inout;
  shortint unsigned ushort_result, ushort_out, ushort_inout;
  int int_result, int_out, int_inout;
  int unsigned uint_result, uint_out, uint_inout;
  longint long_result, long_out, long_inout;
  longint unsigned ulong_result, ulong_out, ulong_inout;
  real real_result, real_out, real_inout;
  shortreal single_result, single_out, single_inout;
  bit bit_result, bit_out, bit_inout;
  logic logic_result, logic_out, logic_inout;
  chandle cell_result, cell_out, cell_inout;

  function automatic void check(string what, longint got, longint want);
    if (got !== want) $fatal(1, "%s was %0d, expected %0d", what, got, want);
  endfunction

  function automatic void check_real(string what, real got, real want);
    if (got != want) $fatal(1, "%s was %g, expected %g", what, got, want);
  endfunction

  function automatic void check_logic(string what, logic got, logic want);
    if (got !== want) $fatal(1, "%s was %b, expected %b", what, got, want);
  endfunction

  initial begin
    byte_inout = -100;
    byte_result = pass_byte(-5, byte_out, byte_inout);
    check("byte result", byte_result, -7);
    check("byte output", byte_out, -128);
    check("byte inout", byte_inout, 99);

    ubyte_inout = 200;
    ubyte_result = pass_byte_unsigned(255, ubyte_out, ubyte_inout);
    check("byte unsigned result", ubyte_result, 254);
    check("byte unsigned output", ubyte_out, 129);
    check("byte unsigned inout", ubyte_inout, 201);

    short_inout = -30000;
    short_result = pass_shortint(-300, short_out, short_inout);
    check("shortint result", short_result, -301);
    check("shortint output", short_out, -32768);
    check("shortint inout", short_inout, 30001);

    ushort_inout = 60000;
    ushort_result = pass_shortint_unsigned(65535, ushort_out, ushort_inout);
    check("shortint unsigned result", ushort_result, 65534);
    check("shortint unsigned output", ushort_out, 32769);
    check("shortint unsigned inout", ushort_inout, 60001);

    int_inout = -70000;
    int_result = pass_int(-100000, int_out, int_inout);
    check("int result", int_result, -100001);
    check("int output", int_out, 123456789);
    check("int inout", int_inout, 70001);

    uint_inout = 32'd4000000000;
    uint_result = pass_int_unsigned(32'hFFFF_FFFF, uint_out, uint_inout);
    check("int unsigned result", uint_result, 64'd4294967294);
    check("int unsigned output", uint_out, 64'd2147483649);
    check("int unsigned inout", uint_inout, 64'd4000000001);

    long_inout = 64'h0123_4567_89AB_CDEF;
    long_result = pass_longint(-64'sd5000000000, long_out, long_inout);
    check("longint result", long_result, -64'sd5000000001);
    check("longint output", long_out, 64'sd6000000000);
    check("longint inout", long_inout, 64'h7EDC_BA98_7654_3210);

    ulong_inout = 64'h8000_0000_0000_0005;
    ulong_result =
        pass_longint_unsigned(64'hFFFF_FFFF_FFFF_FFFF, ulong_out, ulong_inout);
    check("longint unsigned result", ulong_result, 64'hFFFF_FFFF_FFFF_FFFE);
    check("longint unsigned result is large", ulong_result > 64'd1, 1);
    check("longint unsigned output", ulong_out, 64'h8000_0000_0000_0001);
    check("longint unsigned inout", ulong_inout, 64'h8000_0000_0000_0006);

    real_inout = 2.5;
    real_result = pass_real(-1.25, real_out, real_inout);
    check_real("real result", real_result, -1.5);
    check_real("real output", real_out, 1.0e100);
    check_real("real inout", real_inout, 3.5);

    single_inout = 2.5;
    single_result = pass_shortreal(-1.25, single_out, single_inout);
    check_real("shortreal result", single_result, -1.5);
    check_real("shortreal output", single_out, 1024.125);
    check_real("shortreal inout", single_inout, 3.5);

    bit_result = pass_bit(1'b1, bit_out, bit_inout);
    check("bit result", bit_result, 1);
    check("bit output", bit_out, 1);
    check("bit inout", bit_inout, 1);

    logic_result = 1'b1;
    logic_out = 1'b1;
    logic_inout = 1'bz;
    logic_result = pass_logic(1'bx, logic_out, logic_inout);
    check_logic("logic result", logic_result, 1'bz);
    check_logic("logic output", logic_out, 1'bx);
    check_logic("logic inout", logic_inout, 1'b0);

    cell_result = pass_chandle(null, cell_out, cell_inout);
    check("the handles that came back",
          which_cells(cell_result, cell_out, cell_inout), 123);

    check("the sum of eleven arguments",
          sum_mixed(1, 2.0, 3, 4.0, 5, 6, 1'b1, 1'b0, "abcd", 100, 1000), 1126);

    check("the foreign side's first failed check", first_failure(), 0);
    $display("All checks passed");
  end
endmodule
