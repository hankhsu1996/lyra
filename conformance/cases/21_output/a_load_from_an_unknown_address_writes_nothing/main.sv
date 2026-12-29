// An address of a memory is an index into it (LRM 21.4), and an index with an x
// or a z in any bit is invalid, so a write through it performs no operation
// (LRM 7.4.5) and creates no entry in an associative array (LRM 7.8.6). A load
// from a start address holding one therefore leaves the memory as it was,
// $fread's as well (LRM 21.3.4.4), and a later load from a known address works.
module Top;
  typedef bit [7:0] grid_t[4];
  typedef bit [7:0] rows_t[2][2];
  grid_t grid = '{8'h60, 8'h61, 8'h62, 8'h63};
  rows_t rows = '{'{8'h20, 8'h21}, '{8'h22, 8'h23}};
  bit [7:0] dyn[] = '{8'h30, 8'h31, 8'h32};
  bit [7:0] queue[$] = '{8'h40, 8'h41, 8'h42};
  bit [7:0] map[integer] = '{0: 8'h50, 9: 8'h59};
  typedef enum bit [7:0] {First = 8'h10, Second = 8'h11, Other = 8'h12} word_t;
  word_t members[3] = '{Other, Other, Other};
  logic [31:0] all_unknown = 'x;
  logic [31:0] one_floating = 32'b1z;
  logic [79:0] unknown_past_64_bits = 80'hx000_0000_0000_0000_0001;
  int fd;

  task automatic check_untouched(string load);
    if (grid != grid_t'{8'h60, 8'h61, 8'h62, 8'h63})
      $fatal(1, "%s changed the fixed-size array to %p", load, grid);
    if (rows != rows_t'{'{8'h20, 8'h21}, '{8'h22, 8'h23}})
      $fatal(1, "%s changed the array of rows to %p", load, rows);
    if (dyn.size() != 3 || dyn[0] !== 8'h30 || dyn[1] !== 8'h31 ||
        dyn[2] !== 8'h32)
      $fatal(1, "%s changed the dynamic array to %p", load, dyn);
    if (queue.size() != 3 || queue[0] !== 8'h40 || queue[1] !== 8'h41 ||
        queue[2] !== 8'h42)
      $fatal(1, "%s changed the queue to %p", load, queue);
    if (map.num() != 2 || map[0] !== 8'h50 || map[9] !== 8'h59)
      $fatal(1, "%s changed the associative array to %p", load, map);
    if (members[0] != Other || members[1] != Other || members[2] != Other)
      $fatal(1, "%s changed the array of an enumeration to %p", load, members);
  endtask

  initial begin
    fd = $fopen("two.txt", "w");
    $fwrite(fd, "10 11\n");
    $fclose(fd);

    $readmemh("two.txt", grid, all_unknown);
    $readmemh("two.txt", rows, all_unknown);
    $readmemh("two.txt", dyn, all_unknown);
    $readmemh("two.txt", queue, all_unknown);
    $readmemh("two.txt", map, all_unknown);
    $readmemh("two.txt", members, all_unknown);
    $readmemh("two.txt", grid[1:2], all_unknown);
    check_untouched("$readmemh from x");

    $readmemb("two.txt", grid, one_floating);
    $readmemb("two.txt", rows, one_floating);
    $readmemb("two.txt", dyn, one_floating);
    $readmemb("two.txt", queue, one_floating);
    $readmemb("two.txt", map, one_floating);
    check_untouched("$readmemb from an address with one z");

    $readmemh("two.txt", grid, unknown_past_64_bits);
    check_untouched("$readmemh from an address with its high bits x");

    fd = $fopen("two.txt", "rb");
    void'($fread(grid, fd, all_unknown));
    void'($fread(dyn, fd, all_unknown));
    void'($fread(queue, fd, one_floating));
    void'($fread(map, fd, all_unknown, 1));
    $fclose(fd);
    check_untouched("$fread from an unknown start");

    $readmemh("two.txt", grid, 2);
    $readmemh("two.txt", map, 9);
    if (grid != grid_t'{8'h60, 8'h61, 8'h10, 8'h11})
      $fatal(1, "a load from 2 made %p", grid);
    if (map.num() != 3 || map[9] !== 8'h10 || map[10] !== 8'h11)
      $fatal(1, "a load from 9 made %p", map);
    $display("All checks passed");
  end
endmodule
