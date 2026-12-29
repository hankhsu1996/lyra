// An associative array is a memory addressed by its indices (LRM 7.4.3,
// 21.4.1), so $fread loads consecutive words of the file at consecutive
// indices, from the start address upward, until the file is spent, as many
// words as the count names are loaded, or the index type has no higher index
// (LRM 21.3.4.4). An index the load reaches is given an entry where it had
// none (LRM 21.4.1), and every other entry, and what an index holding none
// reads (LRM 7.9.11), stays as it was. The start is an index expression, so it
// is taken at the index type (LRM 7.8.4). The call answers how many bytes it
// read.
module Top;
  typedef enum bit [7:0] {LOW = 8'h00, NEXT = 8'h01, HIGH = 8'hff} level_t;
  typedef struct packed {
    bit [7:0] upper;
    bit [7:0] lower;
  } halves_t;

  int fd;
  int got;

  bit [15:0] whole_file[int];
  bit [15:0] counted[int] = '{12: 16'haaaa, 14: 16'hbbbb, default: 16'h7777};
  bit [7:0] crossing_zero[int];
  bit [7:0] top_of_byte[byte];
  bit [7:0] top_of_unsigned[bit [7:0]];
  bit [7:0] by_level[level_t];
  bit [7:0] far[longint unsigned];
  bit [7:0] farthest[longint];
  bit [7:0] cast_start[bit [3:0]];
  halves_t structured[int];
  bit [15:0] cut_short[int];
  bit [7:0] none[int] = '{3: 8'h33};
  bit [7:0] rest;

  task automatic open(string name);
    fd = $fopen(name, "rb");
  endtask

  initial begin
    fd = $fopen("eight.bin", "wb");
    $fwrite(fd, "%c%c%c%c%c%c%c%c",
            8'h01, 8'h02, 8'h03, 8'h04, 8'h05, 8'h06, 8'h07, 8'h08);
    $fclose(fd);

    open("eight.bin");
    got = $fread(whole_file, fd, 100);
    $fclose(fd);
    if (got !== 8 || whole_file.num() != 4 || whole_file[100] !== 16'h0102 ||
        whole_file[101] !== 16'h0304 || whole_file[103] !== 16'h0708)
      $fatal(1, "a load from 100 answered %0d and made %p", got, whole_file);

    // The file goes on where the load stopped.
    open("eight.bin");
    got = $fread(counted, fd, 12, 2);
    void'($fread(rest, fd));
    $fclose(fd);
    if (got !== 4 || counted.num() != 3 || counted[12] !== 16'h0102 ||
        counted[13] !== 16'h0304 || counted[14] !== 16'hbbbb)
      $fatal(1, "a load of two words answered %0d and made %p", got, counted);
    if (counted[99] !== 16'h7777)
      $fatal(1, "an index with no entry read %h, expected 7777", counted[99]);
    if (rest !== 8'h05)
      $fatal(1, "the byte after a load of two words was %h, expected 05",
             rest);

    open("eight.bin");
    got = $fread(crossing_zero, fd, -2, 4);
    $fclose(fd);
    if (got !== 4 || crossing_zero.num() != 4 || crossing_zero[-2] !== 8'h01 ||
        crossing_zero[0] !== 8'h03 || crossing_zero[1] !== 8'h04)
      $fatal(1, "a load from -2 answered %0d and made %p", got, crossing_zero);

    open("eight.bin");
    got = $fread(top_of_byte, fd, 125);
    void'($fread(rest, fd));
    $fclose(fd);
    if (got !== 3 || top_of_byte.num() != 3 || top_of_byte[125] !== 8'h01 ||
        top_of_byte[127] !== 8'h03)
      $fatal(1, "a load up to the index 127 answered %0d and made %p", got,
             top_of_byte);
    if (rest !== 8'h04)
      $fatal(1, "the byte after a full load was %h, expected 04", rest);

    open("eight.bin");
    got = $fread(top_of_unsigned, fd, 254, 8);
    $fclose(fd);
    if (got !== 2 || top_of_unsigned.num() != 2 ||
        top_of_unsigned[254] !== 8'h01 || top_of_unsigned[255] !== 8'h02)
      $fatal(1, "a load up to the index 255 answered %0d and made %p", got,
             top_of_unsigned);

    open("eight.bin");
    got = $fread(by_level, fd, LOW, 2);
    $fclose(fd);
    if (got !== 2 || by_level.num() != 2 || by_level[LOW] !== 8'h01 ||
        by_level[NEXT] !== 8'h02)
      $fatal(1, "a load by an enumerated index answered %0d and made %p", got,
             by_level);

    // Indices past every signed 64-bit number, and the last there is.
    open("eight.bin");
    got = $fread(far, fd, 64'hffff_ffff_ffff_fffd);
    $fclose(fd);
    if (got !== 3 || far.num() != 3 ||
        far[64'hffff_ffff_ffff_fffd] !== 8'h01 ||
        far[64'hffff_ffff_ffff_ffff] !== 8'h03)
      $fatal(1, "a load up to the last 64-bit index answered %0d and made %p",
             got, far);

    open("eight.bin");
    got = $fread(farthest, fd, 64'sh7fff_ffff_ffff_ffff);
    $fclose(fd);
    if (got !== 1 || farthest.num() != 1 ||
        farthest[64'sh7fff_ffff_ffff_ffff] !== 8'h01)
      $fatal(1, "a load of the last signed index answered %0d and made %p",
             got, farthest);

    open("eight.bin");
    got = $fread(cast_start, fd, 8'h2e);
    $fclose(fd);
    if (got !== 2 || cast_start.num() != 2 || cast_start[14] !== 8'h01 ||
        cast_start[15] !== 8'h02)
      $fatal(1, "a load from 8'h2e at a 4-bit index answered %0d and made %p",
             got, cast_start);

    open("eight.bin");
    got = $fread(structured, fd, 5, 1);
    $fclose(fd);
    if (got !== 2 || structured.num() != 1 || structured[5].upper !== 8'h01 ||
        structured[5].lower !== 8'h02)
      $fatal(1, "a load of a structure answered %0d and made %p", got,
             structured);

    fd = $fopen("three.bin", "wb");
    $fwrite(fd, "%c%c%c", 8'haa, 8'hbb, 8'hcc);
    $fclose(fd);
    open("three.bin");
    got = $fread(cut_short, fd, 1);
    $fclose(fd);
    if (got !== 3 || cut_short[1] !== 16'haabb || cut_short.exists(3))
      $fatal(1, "a file of three bytes answered %0d and made %p", got,
             cut_short);

    open("three.bin");
    got = $fread(none, fd, 3, 0);
    $fclose(fd);
    if (got !== 0 || none.num() != 1 || none[3] !== 8'h33)
      $fatal(1, "a load of no word answered %0d and made %p", got, none);
    $display("All checks passed");
  end
endmodule
