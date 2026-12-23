// An indexed part-select counts toward one end of a descending vector and
// toward the other of an ascending one (LRM 11.5.1), and that clause does not
// say which of the two a vector whose bounds are equal is. Lyra takes it as
// descending, as `$increment` answers of it (LRM 20.7), so a vector declared
// [W-1:0] holds its lowest bit at the least significant end of a part starting
// there when W is 1, as it does at any other W, whether the position is
// constant or known only at run time.
module Top;
  localparam int ONE = 1;
  logic [ONE-1:0] one_bit;
  logic [5:5] one_bit_at_5;
  logic [ONE-1:0][3:0] one_row;
  logic [1:0] up;
  logic [1:0] down;
  logic [7:0] rows;
  int idx;

  initial begin
    one_bit = 1'b1;
    idx = 0;
    up = one_bit[idx +: 2];
    down = one_bit[idx -: 2];
    if (up !== 2'bx1 || down !== 2'b1x)
      $fatal(1, "a one-bit vector read %b up and %b down from 0, expected x1 1x",
             up, down);
    up = one_bit[0 +: 2];
    down = one_bit[0 -: 2];
    if (up !== 2'bx1 || down !== 2'b1x)
      $fatal(1, "at a constant it read %b up and %b down, expected x1 1x",
             up, down);

    one_bit = 1'b0;
    one_bit[idx +: 2] = 2'b01;
    if (one_bit !== 1'b1)
      $fatal(1, "writing 01 up from 0 left %b, expected 1", one_bit);
    one_bit[idx +: 2] = 2'b10;
    if (one_bit !== 1'b0)
      $fatal(1, "writing 10 up from 0 left %b, expected 0", one_bit);
    one_bit[idx -: 2] = 2'b10;
    if (one_bit !== 1'b1)
      $fatal(1, "writing 10 down from 0 left %b, expected 1", one_bit);

    one_bit_at_5 = 1'b1;
    idx = 5;
    up = one_bit_at_5[idx +: 2];
    if (up !== 2'bx1)
      $fatal(1, "a vector of bit 5 alone read %b up from 5, expected x1", up);

    one_row = 4'h5;
    idx = 0;
    rows = one_row[idx +: 2];
    if (rows !== 8'hx5)
      $fatal(1, "an array of one row read %h up from row 0, expected x5", rows);
    $display("All checks passed");
  end
endmodule
