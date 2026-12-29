// An address of a memory task is an index into the memory (LRM 21.4), and the
// standard does not say whether it may be a real: LRM 6.12 forbids a real index
// of a bit-select or a part-select of a vector, LRM 7.8.4 one of an associative
// array's select, and neither names an address. To Lyra such an address is the
// integer the real rounds to, a half going away from zero (LRM 6.12.1), as a
// start and as a finish, constant or not.
module Top;
  typedef bit [7:0] grid_t[4];
  typedef bit [7:0] below_t[-2:1];
  grid_t grid = '{8'h10, 8'h11, 8'h12, 8'h13};
  below_t below = '{8'h20, 8'h21, 8'h22, 8'h23};
  bit [7:0] queue[$] = '{8'h30, 8'h31, 8'h32};
  bit [7:0] map[int];
  bit [7:0] back[2];
  real start = 1.4;
  shortreal finish = 1.5;
  int fd;

  initial begin
    fd = $fopen("two.hex", "w");
    $fwrite(fd, "41 42\n");
    $fclose(fd);
    fd = $fopen("two.bin", "w");
    $fwrite(fd, "101 110\n");
    $fclose(fd);

    $readmemh("two.hex", grid, start, finish);
    if (grid != grid_t'{8'h10, 8'h41, 8'h42, 8'h13})
      $fatal(1, "a load from 1.4 to 1.5 made %p", grid);
    $readmemb("two.bin", grid, 2.5, 1.5);
    if (grid != grid_t'{8'h10, 8'h41, 8'h06, 8'h05})
      $fatal(1, "a load from 2.5 to 1.5 made %p", grid);

    start = -1.5;
    $readmemh("two.hex", below, start);
    if (below != below_t'{8'h41, 8'h42, 8'h22, 8'h23})
      $fatal(1, "a load from -1.5 made %p", below);
    $readmemh("two.hex", queue, 0.5);
    if (queue.size() != 3 || queue[0] !== 8'h30 || queue[1] !== 8'h41 ||
        queue[2] !== 8'h42)
      $fatal(1, "a load of a queue from 0.5 made %p", queue);
    $readmemh("two.hex", map, start);
    if (map.num() != 2 || map[-2] !== 8'h41 || map[-1] !== 8'h42)
      $fatal(1, "a load of an associative array from -1.5 made %p", map);
  end

  // The dumps run once the loads are over.
  initial begin
    bit [7:0] word;
    #1;
    start = 0.6;
    $writememh("out.hex", grid, start, 2.4);
    $readmemh("out.hex", back);
    if (back[0] !== 8'h41 || back[1] !== 8'h06)
      $fatal(1, "a dump from 0.6 to 2.4 wrote %p", back);
    $writememb("out.bin", grid, 2.5);
    fd = $fopen("out.bin", "r");
    if ($fscanf(fd, "%b", word) != 1 || word !== 8'h05)
      $fatal(1, "a dump from 2.5 wrote %b", word);
    $fclose(fd);
    $display("All checks passed");
  end
endmodule
