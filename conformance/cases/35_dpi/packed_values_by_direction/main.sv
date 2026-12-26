// A packed value is passed by a pointer to its canonical form in every
// direction (LRM 35.5.6, Annex H.7.7, H.8.7, H.8.8). An `integer` and a `time`
// are packed 4-state values of 32 and 64 bits (LRM 6.11, Annex H.7.3), a packed
// array of one bit is a packed array and no scalar (LRM 7.4.1, Annex H.7.3),
// and one of several dimensions is the one-dimensional array of all its bits,
// with the first dimension the most significant (Annex H.7.5). The bits of the
// last element past the value's width are not determined (Annex H.7.7), so what
// the foreign side leaves in them reaches nothing.
module Top;
  typedef struct packed {logic only;} one_bit_t;
  typedef enum integer {
    kZero = 0,
    kLarge = 70000
  } number_t;

  import "DPI-C" function void pass_integer(
      input integer i, output integer o, inout integer io);
  import "DPI-C" function void pass_time(
      input time i, output time o, inout time io);
  import "DPI-C" function void pass_number(
      input number_t i, output number_t o, inout number_t io);
  import "DPI-C" function void pass_wide(
      input logic [39:0] i, output logic [39:0] o, inout logic [39:0] io);
  import "DPI-C" function void fill_past_the_width(
      output bit [4:0] o, inout bit [4:0] io);
  import "DPI-C" function void pass_one_bit(
      input logic [0:0] i, output logic [0:0] o, input bit [0:0] b,
      input one_bit_t s, output one_bit_t t);
  import "DPI-C" function void pass_dimensions(
      input bit [3:2][0:2][7:0] i, output bit [1:0][2:0][3:0] o);
  import "DPI-C" function int first_failure();

  integer integer_out, integer_inout;
  time time_out, time_inout;
  number_t number_out, number_inout;
  logic [39:0] wide_in, wide_out, wide_inout;
  bit [4:0] narrow_out, narrow_inout;
  logic [0:0] one_out;
  one_bit_t one_in_structure, one_out_structure;
  bit [3:2][0:2][7:0] bytes;
  bit [1:0][2:0][3:0] nibbles;

  function automatic void check(
      string what, logic [63:0] got, logic [63:0] want);
    if (got !== want) $fatal(1, "%s was %h, expected %h", what, got, want);
  endfunction

  initial begin
    integer_inout = -1;
    pass_integer(32'b1x0z, integer_out, integer_inout);
    check("integer output", {60'b0, integer_out[3:0]}, {60'b0, 4'bzx01});
    check("integer inout", {32'b0, integer_inout}, 64'h7FFF_FFFF);

    time_inout = 64'h0000_0003_0000_0004;
    pass_time(64'h0000_0001_8000_0002, time_out, time_inout);
    check("time output", time_out, 64'hFFFF_FFFF_0000_0003);
    check("time inout", time_inout, 64'h0000_0007_0000_0004);

    number_inout = kLarge;
    pass_number(kLarge, number_out, number_inout);
    check("enumeration output", number_out, 70000);
    check("enumeration inout", number_inout, 0);

    wide_in = 40'hA5_1234_5670;
    wide_in[0] = 1'bx;
    wide_in[1] = 1'bz;
    wide_in[39] = 1'bx;
    wide_inout = 40'h01_0000_0002;
    pass_wide(wide_in, wide_out, wide_inout);
    check("40-bit output", wide_out, 40'h5A_8765_4321);
    check("40-bit inout", wide_inout, {8'h0z, 32'h0000_000x});

    narrow_inout = 5'h1F;
    fill_past_the_width(narrow_out, narrow_inout);
    check("5-bit output", narrow_out, 5'h05);
    check("5-bit inout", narrow_inout, 5'h0A);

    one_in_structure.only = 1'bz;
    one_out = 1'b0;
    one_out_structure.only = 1'b1;
    pass_one_bit(1'b1, one_out, 1'b1, one_in_structure, one_out_structure);
    check("one-bit output", {63'b0, one_out}, {63'b0, 1'bx});
    check("one-bit structure output", one_out_structure.only, 0);

    bytes = '0;
    bytes[3][0] = 8'hA5;
    bytes[2][0] = 8'h77;
    bytes[2][2] = 8'h3C;
    pass_dimensions(bytes, nibbles);
    check("the first nibble", nibbles[1][2], 4'h1);
    check("the last nibble", nibbles[0][0], 4'h6);

    if (first_failure() !== 0)
      $fatal(1, "the foreign side's check %0d failed", first_failure());
    $display("All checks passed");
  end
endmodule
