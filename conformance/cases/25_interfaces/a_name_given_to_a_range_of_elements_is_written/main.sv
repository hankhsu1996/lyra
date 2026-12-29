// A modport may give an output a name for a range of the elements of an unpacked
// array (LRM 25.5.4). The name has the type of that range, so an element or a
// range of elements may be selected from it, and a write to what is selected
// reaches those elements of the array. An index the range does not have is
// invalid and a write to it does nothing, even where the array has an element
// there, and so does a write at an index holding x (LRM 7.4.5).
typedef struct {
  logic [7:0] tag;
  int count;
} Entry;

typedef logic [7:0] Bytes[8];
typedef int Grid[4][3];
typedef int Counts[4];
typedef union {
  logic [7:0] bytes[4];
  logic [7:0] same[4];
} Either;

interface Bus;
  Bytes up;
  logic [7:0] down[7:0];
  Entry entries[4];
  Grid grid;
  Counts log;
  Either either;

  modport drive(
    output .up(up[2:5]),
    output .down(down[5:2]),
    output .entries(entries[1:2]),
    output .grid(grid[1:2]),
    output .log(log[1:2]),
    output .bytes(either.bytes[1:2])
  );
endinterface

module Drives(Bus.drive bus);
  int calls = 0;
  int zero = 0;
  logic [31:0] unknown = 'x;

  function automatic int next(int index);
    calls++;
    return index;
  endfunction

  task automatic give(output logic [7:0] value);
    value = 8'h77;
  endtask

  initial begin
    #1;
    bus.up[2] = 8'ha2;
    bus.up[next(3)] = 8'ha3;
    bus.up[4] <= 8'ha4;
    bus.up[1] = 8'hff;
    bus.up[6] <= 8'hff;
    bus.up[unknown] = 8'hff;
    bus.up[zero - 1] = 8'hff;
    give(bus.up[5]);

    bus.down[5] = 8'hb5;
    bus.down[next(2)][3:0] = 4'hc;
    bus.down[6] = 8'hff;
    bus.down[4:3] = '{8'hb4, 8'hb3};

    bus.entries[1].count = 11;
    bus.entries[2] = '{tag: 8'h22, count: 22};
    bus.entries[3].count = 99;
    bus.grid[2][1] = 21;
    bus.grid[1] = '{10, 11, 12};
    bus.grid[0][0] = 99;
    bus.log[next(1)] += 5;
    bus.log[2]++;
    bus.bytes[2] = 8'hc2;
    bus.bytes[3] = 8'hff;
    #2;
    bus.bytes[1:2] = '{8'hd1, 8'hd2};
    bus.up[next(3) +: 2] = '{8'hd3, 8'hd4};
    bus.up[4:5] <= '{8'he4, 8'he5};
    {bus.log[1], bus.log[2]} = {32'd7, 32'd0};
    {>> {bus.log with [2:2]}} = 32'd8;
  end
endmodule

module Top;
  Bus bus();
  Drives drives(bus);
  virtual Bus.drive handle = bus;
  int second_changes = 0;

  always @(bus.up[3]) second_changes++;

  initial begin
    foreach (bus.up[i]) bus.up[i] = 8'h10 + 8'(i);
    foreach (bus.down[i]) bus.down[i] = 8'h20 + 8'(i);
    foreach (bus.entries[i]) bus.entries[i] = '{tag: 8'h00, count: i};
    foreach (bus.grid[i, j]) bus.grid[i][j] = 0;
    foreach (bus.log[i]) bus.log[i] = i;
    bus.either.bytes = '{8'h40, 8'h41, 8'h42, 8'h43};
    #0 second_changes = 0;
    #2;
    if (bus.up !==
        Bytes'{8'h10, 8'h11, 8'ha2, 8'ha3, 8'ha4, 8'h77, 8'h16, 8'h17})
      $fatal(1, "up was %p", bus.up);
    if (bus.down !==
        Bytes'{8'h27, 8'h26, 8'hb5, 8'hb4, 8'hb3, 8'h2c, 8'h21, 8'h20})
      $fatal(1, "down was %p", bus.down);
    if (bus.entries[0].count !== 0 || bus.entries[1].count !== 11 ||
        bus.entries[1].tag !== 8'h00 || bus.entries[2].count !== 22 ||
        bus.entries[2].tag !== 8'h22 || bus.entries[3].count !== 3)
      $fatal(1, "entries were %p", bus.entries);
    if (bus.grid !== Grid'{'{0, 0, 0}, '{10, 11, 12}, '{0, 21, 0}, '{0, 0, 0}})
      $fatal(1, "grid was %p", bus.grid);
    if (bus.log !== Counts'{0, 6, 3, 3}) $fatal(1, "log was %p", bus.log);
    if (bus.either.bytes[0] !== 8'h40 || bus.either.bytes[1] !== 8'h41 ||
        bus.either.bytes[2] !== 8'hc2 || bus.either.bytes[3] !== 8'h43)
      $fatal(1, "the union's bytes were %p", bus.either.bytes);
    if (drives.calls !== 3)
      $fatal(1, "%0d indices were computed, expected 3", drives.calls);
    #2;
    if (bus.up !==
        Bytes'{8'h10, 8'h11, 8'ha2, 8'hd3, 8'he4, 8'he5, 8'h16, 8'h17})
      $fatal(1, "after the ranges up was %p", bus.up);
    if (bus.log !== Counts'{0, 7, 8, 3})
      $fatal(1, "in the end log was %p", bus.log);
    if (bus.either.bytes[0] !== 8'h40 || bus.either.bytes[1] !== 8'hd1 ||
        bus.either.bytes[2] !== 8'hd2 || bus.either.bytes[3] !== 8'h43)
      $fatal(1, "in the end the union's bytes were %p", bus.either.bytes);
    if (drives.calls !== 4)
      $fatal(1, "%0d indices were computed, expected 4", drives.calls);
    if (second_changes !== 2)
      $fatal(1, "up[3] changed %0d times, expected 2", second_changes);

    handle.up[2] = 8'h01;
    handle.up[4:5] = '{8'h02, 8'h03};
    handle.up[7] = 8'hff;
    if (bus.up !==
        Bytes'{8'h10, 8'h11, 8'h01, 8'hd3, 8'h02, 8'h03, 8'h16, 8'h17})
      $fatal(1, "through the handle up was %p", bus.up);
    $display("All checks passed");
  end
endmodule
