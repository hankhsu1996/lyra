// An aggregate parameter -- an unpacked array or an unpacked structure -- holds
// the value it was assigned as a whole, and every use of it reads that value
// (LRM 6.20.2): an element by a constant or a computed index, an element of an
// element, a member, a member of an element, an element of a member, the whole
// value copied, compared, passed to a function, and iterated and reduced by an
// array method. That holds whatever the parts are -- two-state and
// four-state values holding x and z, enumeration members, reals of both widths,
// strings -- and whichever way the array's range runs.
module Top;
  typedef enum logic [1:0] {
    kRed,
    kGreen,
    kBlue
  } color_t;

  typedef struct {
    int id;
    logic [7:0] tag;
  } entry_t;

  typedef struct {
    color_t color;
    real scale;
    shortreal ratio;
    int row[3];
  } shape_t;

  typedef int row_t[3];

  localparam int Index[5] = '{3, 4, 0, 1, 2};
  localparam int Descending[4:0] = '{40, 30, 20, 10, 0};
  localparam int Table[2][3] = '{'{1, 2, 3}, '{4, 5, 6}};
  localparam logic [3:0] Nibbles[3] = '{4'b10x1, 4'bz0z0, 4'hf};
  localparam entry_t Entries[2] = '{'{id: 7, tag: 8'h5a}, '{id: 9, tag: 8'hx3}};
  localparam shape_t Shape = '{
      color: kBlue, scale: 2.5, ratio: 0.25, row: '{10, 20, 30}};
  localparam string Names[2] = '{"alpha", "beta"};

  function automatic int SumOf(int values[5]);
    int total = 0;
    foreach (values[i]) total += values[i];
    return total;
  endfunction

  int read_by_index;
  int read_descending;
  int table_total;
  int copied[5];
  int iterated_total;
  int reduced_total;

  initial begin
    for (int i = 0; i < 5; i++) read_by_index = read_by_index * 10 + Index[i];
    for (int i = 4; i >= 0; i--)
      read_descending = read_descending + Descending[i] * (i + 1);
    for (int x = 0; x < 2; x++)
      for (int y = 0; y < 3; y++) table_total += Table[x][y] * (x + 1);
    copied = Index;
    foreach (Index[i]) iterated_total += Index[i] * i;
    reduced_total = Index.sum();
  end

  final begin
    if (read_by_index !== 34012)
      $fatal(1, "elements read in order made %0d, expected 34012",
             read_by_index);
    if (read_descending !== 400)
      $fatal(1, "a descending array's elements made %0d, expected 400",
             read_descending);
    if (Descending[4] !== 40 || Descending[0] !== 0)
      $fatal(1, "a descending array held %0d and %0d at its ends",
             Descending[4], Descending[0]);
    if (table_total !== 36)
      $fatal(1, "an array of arrays made %0d, expected 36", table_total);
    if (Table[1] != row_t'('{4, 5, 6}))
      $fatal(1, "an element of an array of arrays was %p", Table[1]);

    if (Nibbles[0] !== 4'b10x1 || Nibbles[1] !== 4'bz0z0 || Nibbles[2] !== 4'hf)
      $fatal(1, "four-state elements were %b %b %b", Nibbles[0], Nibbles[1],
             Nibbles[2]);

    if (Entries[0].id !== 7 || Entries[0].tag !== 8'h5a)
      $fatal(1, "the first entry was %p", Entries[0]);
    if (Entries[1].id !== 9 || Entries[1].tag !== 8'hx3)
      $fatal(1, "the second entry was %p", Entries[1]);

    if (Shape.color !== kBlue)
      $fatal(1, "an enumeration member was %s", Shape.color.name());
    if (Shape.scale != 2.5 || Shape.ratio != 0.25)
      $fatal(1, "real members were %f and %f", Shape.scale, Shape.ratio);
    if (Shape.row[2] !== 30)
      $fatal(1, "an element of an array member was %0d", Shape.row[2]);

    if (Names[0] != "alpha" || Names[1] != "beta")
      $fatal(1, "string elements were %s and %s", Names[0], Names[1]);

    if (copied != Index)
      $fatal(1, "a copy was %p, expected %p", copied, Index);
    if (SumOf(Index) !== 10)
      $fatal(1, "a function handed the array summed %0d", SumOf(Index));
    if (iterated_total !== 15)
      $fatal(1, "iterating the array made %0d, expected 15", iterated_total);
    if (reduced_total !== 10)
      $fatal(1, "the array's sum was %0d, expected 10", reduced_total);
    $display("All checks passed");
  end
endmodule
