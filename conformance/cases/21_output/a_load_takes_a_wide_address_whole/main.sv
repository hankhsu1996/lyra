// An address of a memory is an index into it (LRM 21.4), of any width the call
// writes. One past the last index is outside the memory whatever its low bits
// are, so a load from it writes nothing (LRM 7.4.5), $fread's as well (LRM
// 21.3.4.4). An associative array takes an index as its index type does (LRM
// 7.8.4), so there the low bits are the index.
module Top;
  typedef bit [7:0] grid_t[4];
  typedef bit [7:0] below_t[-1:2];
  grid_t grid = '{8'h60, 8'h61, 8'h62, 8'h63};
  below_t below = '{8'h70, 8'h71, 8'h72, 8'h73};
  bit [7:0] queue[$] = '{8'h40, 8'h41, 8'h42};
  bit [7:0] map[int];
  int fd;

  initial begin
    fd = $fopen("two.txt", "w");
    $fwrite(fd, "a0 a1\n");
    $fclose(fd);

    $readmemh("two.txt", grid, 80'h1_0000_0000_0000_0001);
    $readmemh("two.txt", queue, 80'h1_0000_0000_0000_0001);
    // All ones is a large number, and -1 only where it is signed.
    $readmemh("two.txt", below, 64'hffff_ffff_ffff_ffff);
    fd = $fopen("two.txt", "rb");
    void'($fread(grid, fd, 80'h1_0000_0000_0000_0001));
    $fclose(fd);
    if (grid != grid_t'{8'h60, 8'h61, 8'h62, 8'h63})
      $fatal(1, "a load past the last index changed the memory to %p", grid);
    if (queue.size() != 3 || queue[1] !== 8'h41 || queue[2] !== 8'h42)
      $fatal(1, "a load past the last index changed the queue to %p", queue);
    if (below != below_t'{8'h70, 8'h71, 8'h72, 8'h73})
      $fatal(1, "an unsigned address of all ones changed %p", below);

    $readmemh("two.txt", below, 64'shffff_ffff_ffff_ffff);
    if (below != below_t'{8'ha0, 8'ha1, 8'h72, 8'h73})
      $fatal(1, "a load from -1 made %p", below);
    $readmemh("two.txt", map, 80'h1_0000_0000_0000_0005);
    if (map.num() != 2 || map[5] !== 8'ha0 || map[6] !== 8'ha1)
      $fatal(1, "a load from an address of 80 bits made %p", map);
    $display("All checks passed");
  end
endmodule
