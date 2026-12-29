// @reports: warning line=31
// @reports: warning line=32
// @reports: warning line=33
// @reports: warning line=50
// @reports: warning line=51
// @reports: warning line=52
//
// The standard says what a write through an index holding x or z does (LRM
// 7.4.5, 7.8.6), and not what a memory task does with such an address: whether
// a finish address holding one still leaves a range to load, whether a dump
// writes a file, and whether an associative array of a 2-state index type first
// casts the x away (LRM 7.8.4). To Lyra such an address names no element, so
// the call moves no word, leaves the file it would have written alone, and
// warns. $fread answers 0, and $ferror says why. The bits an associative array's
// index type does not have are not looked at.
module Top;
  typedef bit [7:0] grid_t[4];
  grid_t grid = '{8'h10, 8'h11, 8'h12, 8'h13}, back;
  bit [7:0] map[int] = '{0: 8'h50};
  logic [31:0] unknown = 'x;
  logic [63:0] unknown_past_the_index = {32'hx, 32'd5};
  string text;
  int fd;
  int code;

  initial begin
    fd = $fopen("two.hex", "w");
    $fwrite(fd, "41 42\n");
    $fclose(fd);

    $readmemh("two.hex", map, unknown);
    $readmemh("two.hex", grid, 1, unknown);
    $readmemh("two.hex", grid, unknown, 3);
    if (map.num() != 1 || map[0] !== 8'h50)
      $fatal(1, "a load from x changed the associative array to %p", map);
    if (grid != grid_t'{8'h10, 8'h11, 8'h12, 8'h13})
      $fatal(1, "a load of an unknown range changed the memory to %p", grid);

    $readmemh("two.hex", map, unknown_past_the_index);
    if (map.num() != 3 || map[5] !== 8'h41 || map[6] !== 8'h42)
      $fatal(1, "a load from an index with x past its type made %p", map);
    map.delete(5);
    map.delete(6);
  end

  // The dumps run once the loads are over, each over a file already there.
  initial begin
    #1;
    $writememh("kept.hex", grid);
    $writememh("kept.hex", grid, unknown);
    $writememh("kept.hex", map, unknown);
    $writememb("kept.hex", grid, 0, unknown);
    $readmemh("kept.hex", back);
    if (back != grid)
      $fatal(1, "a dump of an unknown range wrote over the file, now %p", back);

    fd = $fopen("two.hex", "rb");
    code = $fread(map, fd, unknown);
    if (code !== 0) $fatal(1, "$fread from x answered %0d", code);
    if ($ferror(fd, text) == 0 || text == "")
      $fatal(1, "$ferror after $fread from x says \"%s\"", text);
    if (map.num() != 1) $fatal(1, "$fread from x made %p", map);
    $fclose(fd);
    $display("All checks passed");
  end
endmodule
