// $fread reads a file byte by byte, big endian: the first byte read fills the
// most significant location of a word, and where a word's width is not a
// whole number of bytes, not all of what is read is loaded, because of
// truncation (LRM 21.3.4.4). Which end the truncation drops the standard does
// not say. Lyra reads the bytes a word spans as one value and truncates it as
// an assignment does (LRM 10.7), so a word keeps the low bits of that value
// and drops the leading bits of the first byte, in a memory of 9-bit words and
// in one packed variable of 100 bits alike; a word written out as whole bytes,
// zeros ahead of it, then reads back as it was. A word the file ends inside
// holds zeros for the bytes it lacked. This case holds Lyra to that.
module Top;
  int fd;
  bit [8:0] nine_bit[0:3];
  int nine_bit_count;
  bit [99:0] odd_width;
  int odd_width_count;

  initial begin
    fd = $fopen("nine.bin", "wb");
    $fwrite(fd, "%c%c%c%c%c%c%c", 8'h01, 8'h23, 8'h00, 8'hFF, 8'h82, 8'h45, 8'h01);
    $fclose(fd);
    fd = $fopen("nine.bin", "rb");
    nine_bit_count = $fread(nine_bit, fd);
    $fclose(fd);

    fd = $fopen("odd.bin", "wb");
    $fwrite(fd, "%c%c%c%c%c%c%c%c%c%c%c%c%c",
            8'hAB, 8'hCD, 8'h12, 8'h34, 8'h56, 8'h78, 8'h9A, 8'hBC,
            8'hDE, 8'hF0, 8'h11, 8'h22, 8'h33);
    $fclose(fd);
    fd = $fopen("odd.bin", "rb");
    odd_width_count = $fread(odd_width, fd);
    $fclose(fd);
  end

  final begin
    if (nine_bit_count !== 7)
      $fatal(1, "filling 9-bit words from seven bytes returned %0d, expected 7",
             nine_bit_count);
    if (nine_bit[0] !== 9'h123 || nine_bit[1] !== 9'h0FF ||
        nine_bit[2] !== 9'h045 || nine_bit[3] !== 9'h100)
      $fatal(1, "the 9-bit words were %h %h %h %h, expected 123 0ff 045 100",
             nine_bit[0], nine_bit[1], nine_bit[2], nine_bit[3]);
    if (odd_width_count !== 13)
      $fatal(1, "reading a 100-bit destination returned %0d, expected 13",
             odd_width_count);
    if (odd_width !== 100'hBCD123456789ABCDEF0112233)
      $fatal(1, "the 100-bit destination held %h", odd_width);
    $display("All checks passed");
  end
endmodule
