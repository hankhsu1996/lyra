// %u writes a value as binary data and %z writes it with its unknown bits as
// well, and the scan tasks read back each in the form it was written, so a
// value written by one and read by the other comes back as it was: %u's with
// every x and z bit as 0, %z's whole. The data is 32-bit units, the least
// significant first. An unpacked structure is written member by member in
// declaration order, and an unpacked union as its first member whatever its
// later members are, a tagged one holding it included, under a format string
// written in the source or computed by the program (LRM 21.2.1.1, 21.3.3,
// 21.3.4.3 Table 21-7). The byte order inside a unit is the machine's, so each
// check reads back what was written rather than naming the bytes, and every
// value fills its units, since the clause does not say what a unit holds above
// a narrower value. Data that passes through a string holds no zero byte, which
// a string drops (LRM 6.16).
module Top;
  typedef struct {
    bit [31:0] known;
    logic [31:0] unknown;
  } pair;

  typedef struct {
    pair inner;
    bit [63:0] last;
  } nested;

  typedef union {
    bit [31:0] first;
    bit [63:0] second;
  } overlay;

  typedef struct {
    bit [31:0] low;
    bit [31:0] high;
  } two_units;

  typedef union tagged {
    bit [31:0] first;
    bit [63:0] second;
  } choice;

  typedef struct {
    bit [31:0] lead;
    choice held;
    bit [31:0] tail;
  } holder;

  typedef union {
    bit [31:0] first;
    real later;
  } first_written;

  typedef union tagged {
    bit [31:0] valid;
    void none;
  } maybe;

  typedef union tagged {
    two_units both;
    void none;
  } maybe_two_units;

  int fd;
  int read_count;
  string fmt;
  string written;

  bit [31:0] word_in;
  bit [31:0] two_state_in;
  logic [63:0] four_state_in;
  bit [63:0] pair_in;
  logic [63:0] pair_four_state_in;
  bit [127:0] nested_in;
  bit [31:0] overlay_in;
  bit [63:0] computed_in;
  bit [63:0] from_text;
  bit [31:0] text_low;
  bit [31:0] text_high;
  bit [95:0] holder_in;
  bit [95:0] computed_holder_in;
  bit [31:0] first_written_in;
  bit [31:0] maybe_in;
  bit [63:0] maybe_two_units_in;

  pair p;
  nested n;
  overlay o;
  two_units t;
  holder h;
  first_written f;
  maybe m;
  maybe_two_units mt;

  initial begin
    p.known = 32'h0000_005a;
    p.unknown = 32'h1234_x0z1;
    n.inner.known = 32'h11;
    n.inner.unknown = 32'h2233;
    n.last = 64'h0123_4567_89ab_cdef;
    o.first = 32'h7e;
    t.low = 32'h41424344;
    t.high = 32'h45464748;
    h.lead = 32'h1111_1111;
    h.held = tagged first 32'h2222_2222;
    h.tail = 32'h3333_3333;
    f.first = 32'h4444_4444;
    m = tagged valid 32'h5555_5555;
    mt = tagged both '{32'h6666_6666, 32'h7777_7777};

    fd = $fopen("unformatted.bin", "w");
    $fwrite(fd, "%u", 32'h0000_1234);
    $fwrite(fd, "%u", 32'b0101_xxzz_10xz_zx01_0000_1111_xxxx_zzzz);
    $fwrite(fd, "%z", {32'b0101_xxzz_10xz_zx01_0000_1111_xxxx_zzzz,
                       32'b1z0x_0000_xxxx_1111_zzzz_0000_1x1z_0z1x});
    $fwrite(fd, "%u", p);
    $fwrite(fd, "%z", p);
    $fwrite(fd, "%u", n);
    $fwrite(fd, "%u", o);
    fmt = "%u";
    written = $sformatf(fmt, t);
    $fwrite(fd, "%s", written);
    $fwrite(fd, "%u", h);
    $fwrite(fd, "%s", $sformatf(fmt, h));
    $fwrite(fd, "%u%u%u", f, m, mt);
    $fclose(fd);

    word_in = '1;
    two_state_in = '1;
    four_state_in = '1;
    pair_in = '1;
    pair_four_state_in = '1;
    nested_in = '1;
    overlay_in = '1;
    computed_in = '1;
    holder_in = '1;
    computed_holder_in = '1;
    first_written_in = '1;
    maybe_in = '1;
    maybe_two_units_in = '1;
    fd = $fopen("unformatted.bin", "r");
    read_count = $fscanf(fd, "%u%u%z%u%z%u%u%u%u%u%u%u%u", word_in,
                         two_state_in, four_state_in, pair_in,
                         pair_four_state_in, nested_in, overlay_in,
                         computed_in, holder_in, computed_holder_in,
                         first_written_in, maybe_in, maybe_two_units_in);
    $fclose(fd);

    from_text = '1;
    text_low = '1;
    text_high = '1;
    void'($sscanf(written, "%u", from_text));
    void'($sscanf(written, "%u%u", text_low, text_high));
  end

  final begin
    if (read_count !== 13)
      $fatal(1, "reading thirteen items back returned %0d, expected 13",
             read_count);
    if (word_in !== 32'h0000_1234)
      $fatal(1, "a word read back as %h, expected 00001234", word_in);
    if (two_state_in !== 32'b0101_0000_1000_0001_0000_1111_0000_0000)
      $fatal(1, "%%u of a word with x and z bits read back as %b",
             two_state_in);
    if (four_state_in !== {32'b0101_xxzz_10xz_zx01_0000_1111_xxxx_zzzz,
                           32'b1z0x_0000_xxxx_1111_zzzz_0000_1x1z_0z1x})
      $fatal(1, "%%z read back as %b", four_state_in);
    if (pair_in !== {32'h1234_0001, 32'h0000_005a})
      $fatal(1, "%%u of a structure read back as %h", pair_in);
    if (pair_four_state_in !== {32'h1234_x0z1, 32'h0000_005a})
      $fatal(1, "%%z of a structure read back as %h", pair_four_state_in);
    if (nested_in !== {64'h0123_4567_89ab_cdef, 32'h2233, 32'h11})
      $fatal(1, "%%u of a nested structure read back as %h", nested_in);
    if (overlay_in !== 32'h7e)
      $fatal(1, "%%u of a union read back as %h, expected its first member",
             overlay_in);
    if (computed_in !== {32'h45464748, 32'h41424344})
      $fatal(1, "a computed %%u of a structure read back as %h", computed_in);
    if (holder_in !== {32'h3333_3333, 32'h2222_2222, 32'h1111_1111})
      $fatal(1, "%%u of a structure holding a tagged union read back as %h",
             holder_in);
    if (computed_holder_in !== {32'h3333_3333, 32'h2222_2222, 32'h1111_1111})
      $fatal(1, "a computed %%u of a structure holding a tagged union read back as %h",
             computed_holder_in);
    if (first_written_in !== 32'h4444_4444)
      $fatal(1, "%%u of a union with a real member read back as %h",
             first_written_in);
    if (maybe_in !== 32'h5555_5555)
      $fatal(1, "%%u of a tagged union with a void member read back as %h",
             maybe_in);
    if (maybe_two_units_in !== {32'h7777_7777, 32'h6666_6666})
      $fatal(1, "%%u of a tagged union holding a structure read back as %h",
             maybe_two_units_in);
    if (written.len() !== 8)
      $fatal(1, "%%u of two units wrote %0d characters, expected 8",
             written.len());
    if (from_text !== {32'h45464748, 32'h41424344})
      $fatal(1, "text written by %%u read back as %h", from_text);
    if (text_low !== 32'h41424344 || text_high !== 32'h45464748)
      $fatal(1, "two units read back as %h and %h", text_low, text_high);
    $display("All checks passed");
  end
endmodule
