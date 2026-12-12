// %u and %z write a value in 32-bit units (LRM 21.2.1.1), and a structure
// member by member, each as though it were written alone, so a value or a
// member narrower than its units leaves bits of them that it does not fill.
// The clause does not say what those bits hold. Lyra writes them as zeros, as
// the bits above a value's width read in every other conversion, whatever the
// value's signedness, so reading the units back into a wider variable finds
// zeros there.
module Top;
  typedef struct {
    bit [7:0] narrow;
    logic [15:0] middle;
    byte negative;
  } narrow_members;

  int fd;
  int read_count;

  bit [7:0] two_state_in;
  bit [69:0] long_in;
  bit [95:0] members_in;
  logic [95:0] members_four_state_in;

  narrow_members m;

  initial begin
    m.narrow = 8'h5a;
    m.middle = 16'hx0z1;
    m.negative = -1;

    fd = $fopen("narrow.bin", "w");
    $fwrite(fd, "%u", 8'bx1z0_1x01);
    $fwrite(fd, "%u", {6'h2a, 64'h0123_4567_89ab_cdef});
    $fwrite(fd, "%u", m);
    $fwrite(fd, "%z", m);
    $fclose(fd);

    two_state_in = '1;
    long_in = '1;
    members_in = '1;
    members_four_state_in = '1;
    fd = $fopen("narrow.bin", "r");
    read_count = $fscanf(fd, "%u%u%u%z", two_state_in, long_in, members_in,
                         members_four_state_in);
    $fclose(fd);
  end

  final begin
    if (read_count !== 4)
      $fatal(1, "reading four items back returned %0d, expected 4",
             read_count);
    if (two_state_in !== 8'b0100_1001)
      $fatal(1, "%%u of x1z01x01 read back as %b, expected 01001001",
             two_state_in);
    if (long_in !== {6'h2a, 64'h0123_4567_89ab_cdef})
      $fatal(1, "a 70-bit value read back as %h", long_in);
    if (members_in !== {32'h0000_00ff, 32'h0000_0001, 32'h0000_005a})
      $fatal(1, "%%u of narrow members read back as %h", members_in);
    if (members_four_state_in !==
        {32'h0000_00ff, 16'h0000, 16'hx0z1, 32'h0000_005a})
      $fatal(1, "%%z of narrow members read back as %h",
             members_four_state_in);
    $display("All checks passed");
  end
endmodule
