// A select a constraint reads names the position its declaration puts the
// index at (LRM 7.4.5, 11.5.1): a bit of an ascending vector, of an enumeration
// whose base is ascending, an indexed part-select of either direction, an
// element of a multidimensional packed array, and a member of a packed
// structure or union (LRM 7.2.1, 7.3.1). A part-select partly outside the
// vector reads the bits that are inside it.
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

  // Each mask keeps the bits of the part-select the vector has. At a position
  // a state variable gives, then at one the call chooses.
  class PartlyOutside;
    rand bit [7:0] low, high, chosen_low, chosen_high;
    rand bit [0:7] up, chosen_up;
    rand int at_low, at_high;
    int low_end = 1;
    int high_end = 6;
    constraint held {
      (low[low_end -: 4] & 4'b1100) == 4'b1000;
      (high[high_end +: 4] & 4'b0011) == 4'b0001;
      (up[high_end +: 4] & 4'b1100) == 4'b1000;
    }
    constraint chosen {
      at_low == 1;
      at_high == 6;
      (chosen_low[at_low -: 4] & 4'b1100) == 4'b1000;
      (chosen_high[at_high +: 4] & 4'b0011) == 4'b0001;
      (chosen_up[at_high +: 4] & 4'b1100) == 4'b1000;
    }
  endclass

  initial begin
    Draw d;
    PartlyOutside p;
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

    p = new;
    answered = p.randomize();
    if (answered !== 1)
      $fatal(1, "part-selects partly outside answered %0d", answered);
    if (p.low[1:0] !== 2'b10) $fatal(1, "below the vector left %b", p.low);
    if (p.high[7:6] !== 2'b01) $fatal(1, "above the vector left %b", p.high);
    if (p.up[6:7] !== 2'b10) $fatal(1, "past an ascending vector left %b", p.up);
    if (p.chosen_low[1:0] !== 2'b10)
      $fatal(1, "chosen below the vector left %b", p.chosen_low);
    if (p.chosen_high[7:6] !== 2'b01)
      $fatal(1, "chosen above the vector left %b", p.chosen_high);
    if (p.chosen_up[6:7] !== 2'b10)
      $fatal(1, "chosen past an ascending vector left %b", p.chosen_up);
    $display("All checks passed");
  end
endmodule
