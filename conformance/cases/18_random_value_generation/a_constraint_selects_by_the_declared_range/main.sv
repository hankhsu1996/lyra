// A select a constraint reads names the position its declaration puts the
// index at (LRM 7.4.5, 11.5.1): a bit of an ascending vector, of an enumeration
// whose base is ascending, an indexed part-select of either direction, an
// element of a multidimensional packed array, and a member of a packed
// structure or union (LRM 7.2.1, 7.3.1).
module Top;
  typedef enum bit [0:3] { kLow = 4'b0001, kHigh = 4'b1000 } level_t;

  typedef struct packed {
    bit [3:0] upper;
    bit [3:0] lower;
  } pair_t;

  typedef union packed {
    bit [7:0] whole;
    pair_t pair;
  } either_t;

  class Draw;
    rand bit [0:7] up;
    rand bit [7:0] down;
    rand bit [0:7] up_run;
    rand bit [1:0][3:0] grid;
    rand pair_t pair;
    rand either_t either;
    rand bit from_level;
    level_t level;
    constraint by_range {
      up[0] == 1'b1;
      up[1:7] == 7'b0;
      down[2 +: 3] == 3'b101;
      down[7:5] == 3'b0;
      down[1:0] == 2'b0;
      up_run[1 +: 2] == 2'b11;
      up_run[0] == 1'b0;
      up_run[3:7] == 5'b0;
      grid[1] == 4'hC;
      grid[0][3] == 1'b1;
      grid[0][2:0] == 3'b0;
      pair.upper == 4'h5;
      pair.lower == 4'hA;
      either.pair.lower == 4'h3;
      either.pair.upper == 4'h0;
      from_level == level[0];
    }
  endclass

  initial begin
    Draw d;
    int answered;
    d = new;
    d.level = kHigh;
    answered = d.randomize();
    if (answered !== 1) $fatal(1, "randomize answered %0d", answered);
    if (d.up !== 8'h80) $fatal(1, "an ascending bit left %b", d.up);
    if (d.down !== 8'h14) $fatal(1, "an indexed part-select left %b", d.down);
    if (d.up_run !== 8'h60)
      $fatal(1, "an ascending indexed part-select left %b", d.up_run);
    if (d.grid !== 8'hC8) $fatal(1, "a packed array's element left %h", d.grid);
    if (d.pair !== 8'h5A) $fatal(1, "a packed member left %h", d.pair);
    if (d.either.whole !== 8'h03) $fatal(1, "a union's member left %h", d.either);
    if (d.from_level !== 1'b1)
      $fatal(1, "a bit of an ascending enumeration read as %b", d.from_level);
    $display("All checks passed");
  end
endmodule
