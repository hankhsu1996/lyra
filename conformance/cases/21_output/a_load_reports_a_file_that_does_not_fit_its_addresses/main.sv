// @reports: warning line=29
// @reports: warning line=38
// @reports: error line=46
//
// The addresses a call of a load names bound its file (LRM 21.4). A file whose
// word count differs from the number of words the range spans, and that gives no
// address of its own, draws a warning and loads the words it has. An address in
// the file outside the range is an error and ends the load. Both hold of an
// associative array (LRM 21.4.1), and the warning of a memory of several
// dimensions (LRM 21.4.3) however far its range reaches.
module Top;
  bit [7:0] words[int];
  bit [7:0] rows[4][2];
  bit [7:0] exact[int];
  bit [7:0] below_start[int];
  int fd;

  initial begin
    fd = $fopen("two.hex", "w");
    $fwrite(fd, "d0 d1\n");
    $fclose(fd);
    $readmemh("two.hex", exact, 4, 5);
    if (exact.num() != 2 || exact[4] !== 8'hd0 || exact[5] !== 8'hd1)
      $fatal(1, "two words for two indices made %p", exact);
    // Two words for a row of two leaves fill the one address of the range.
    $readmemh("two.hex", rows, 3, 3);
    if (rows[3][0] !== 8'hd0 || rows[3][1] !== 8'hd1)
      $fatal(1, "two words for one row made %p", rows);
    $readmemh("two.hex", words, 4, 6);
    if (words.num() != 2 || words[4] !== 8'hd0 || words[5] !== 8'hd1)
      $fatal(1, "two words for three indices made %p", words);

    // The range spans more words than 64 bits count, and the file has none.
    rows[3][0] = 8'h33;
    fd = $fopen("none.hex", "w");
    $fwrite(fd, "// no word\n");
    $fclose(fd);
    $readmemh("none.hex", rows, 0, 64'h7fff_ffff_ffff_ffff);
    if (rows[3][0] !== 8'h33 || rows[3][1] !== 8'hd1)
      $fatal(1, "a file of no words changed the memory to %p", rows);

    fd = $fopen("below.hex", "w");
    $fwrite(fd, "c0 @1 c1\n");
    $fclose(fd);
    $display("Ready for the report");
    $readmemh("below.hex", below_start, 2);
    if (below_start.num() != 1 || below_start[2] !== 8'hc0)
      $fatal(1, "an address below the start made %p", below_start);
    $display("All checks passed");
  end
endmodule
