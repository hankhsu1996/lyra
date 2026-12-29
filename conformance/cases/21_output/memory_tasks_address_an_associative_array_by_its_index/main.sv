// An address of a memory task is an index into the memory (LRM 21.4), and an
// associative array takes one at its index type and orders them as that type
// does (LRM 7.8.4). So a load runs upward to the highest index the type has and
// stores nothing past it, rather than starting over at the lowest, and an
// address in the file is taken at the index type too. The addresses a call
// names bound an associative array as they bound any other memory (LRM 21.4,
// 21.5), so a dump from a start writes no lower index.
module Top;
  int fd;

  bit [7:0] two_bits[bit [1:0]];
  bit [7:0] signed_byte[byte];
  bit [7:0] counting_down[int];

  bit [7:0] source[int];
  bit [7:0] from_start[int];
  bit [7:0] in_range[int];
  bit [7:0] far_source[longint unsigned];
  bit [7:0] far_from_start[longint unsigned];
  bit [7:0] far_in_range[longint unsigned];

  initial begin
    fd = $fopen("six.hex", "w");
    $fwrite(fd, "a0 a1 a2 a3 a4 a5\n");
    $fclose(fd);

    $readmemh("six.hex", two_bits, 0);
    if (two_bits.num() != 4 || two_bits[0] !== 8'ha0 || two_bits[1] !== 8'ha1 ||
        two_bits[2] !== 8'ha2 || two_bits[3] !== 8'ha3)
      $fatal(1, "six words at indices of two bits made %p", two_bits);

    $readmemh("six.hex", signed_byte, 126);
    if (signed_byte.num() != 2 || signed_byte[126] !== 8'ha0 ||
        signed_byte[127] !== 8'ha1)
      $fatal(1, "a load from 126 at indices of a byte made %p", signed_byte);

    fd = $fopen("negative.hex", "w");
    $fwrite(fd, "@80 b0 @ff b1 b2\n");
    $fclose(fd);
    signed_byte.delete();
    $readmemh("negative.hex", signed_byte);
    if (signed_byte.num() != 3 || signed_byte[-128] !== 8'hb0 ||
        signed_byte[-1] !== 8'hb1 || signed_byte[0] !== 8'hb2)
      $fatal(1, "addresses 80 and ff at indices of a byte made %p",
             signed_byte);

    source = '{-4: 8'h01, 0: 8'h02, 3: 8'h03, 9: 8'h04};
    $writememh("from_start.hex", source, 2);
    $readmemh("from_start.hex", from_start);
    if (from_start.num() != 2 || from_start[3] !== 8'h03 ||
        from_start[9] !== 8'h04)
      $fatal(1, "a dump from 2 reloaded as %p", from_start);
    $writememh("in_range.hex", source, -4, 3);
    $readmemh("in_range.hex", in_range);
    if (in_range.num() != 3 || in_range[-4] !== 8'h01 || in_range[3] !== 8'h03)
      $fatal(1, "a dump from -4 to 3 reloaded as %p", in_range);

    // An unsigned index past every signed 64-bit number is above the others.
    far_source[1] = 8'h01;
    far_source[5] = 8'h05;
    far_source[64'hffff_ffff_8000_0000] = 8'h80;
    $writememh("far.hex", far_source, 2);
    $readmemh("far.hex", far_from_start);
    if (far_from_start.num() != 2 || far_from_start[5] !== 8'h05 ||
        far_from_start[64'hffff_ffff_8000_0000] !== 8'h80)
      $fatal(1, "an unsigned dump from 2 reloaded as %p", far_from_start);
    $writememh("far.hex", far_source, 5, 64'hffff_ffff_ffff_ffff);
    $readmemh("far.hex", far_in_range);
    if (far_in_range != far_from_start)
      $fatal(1, "an unsigned dump up to the last index reloaded as %p",
             far_in_range);

    fd = $fopen("two.hex", "w");
    $fwrite(fd, "d0 d1\n");
    $fclose(fd);
    $readmemh("two.hex", counting_down, 0, -1);
    if (counting_down.num() != 2 || counting_down[0] !== 8'hd0 ||
        counting_down[-1] !== 8'hd1)
      $fatal(1, "a load counting down past 0 made %p", counting_down);
    $display("All checks passed");
  end
endmodule
