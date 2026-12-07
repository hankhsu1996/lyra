// An assignment pattern written in procedural code is an expression, giving
// a fixed-size array a value element for element each time it is evaluated
// (LRM 10.9, 10.9.1). The array it gives is a value of its own: writing an
// element of the array it was assigned to changes nothing the pattern gives
// the next time, whether every element is a literal, some are computed, or
// the elements are strings, structures, reals, four-state vectors or arrays.
// A pattern given to a function is the argument's value (LRM 13.5.1).
module Top;
  typedef int row_t[3];

  typedef struct {
    int id;
    string name;
  } entry_t;

  function automatic int SumOf(row_t row);
    return row[0] + row[1] + row[2];
  endfunction

  initial begin
    int literals[3];
    int computed[3];
    int mixed[3];
    logic [3:0] nibbles[3];
    real reals[2];
    shortreal shorts[2];
    string names[2];
    entry_t entries[2];
    int rows[2][3];
    int single[1];
    int single_of_single[1][1];
    string who;

    for (int i = 0; i < 3; i++) begin
      literals = '{1, 2, 3};
      if (literals[0] !== 1 || literals[1] !== 2 || literals[2] !== 3)
        $fatal(1, "literals in round %0d were %0d %0d %0d, expected 1 2 3", i,
               literals[0], literals[1], literals[2]);
      literals[0] += 10 * (i + 1);
      literals[2] = -1;

      computed = '{i, i * 2, i + 5};
      if (computed[0] !== i || computed[1] !== i * 2 || computed[2] !== i + 5)
        $fatal(1, "computed in round %0d were %0d %0d %0d", i, computed[0],
               computed[1], computed[2]);

      mixed = '{7, i, 9};
      if (mixed[0] !== 7 || mixed[1] !== i || mixed[2] !== 9)
        $fatal(1, "mixed in round %0d were %0d %0d %0d", i, mixed[0], mixed[1],
               mixed[2]);
      mixed[1] = 100;

      nibbles = '{4'b10x1, 4'bz0z0, 4'(i)};
      if (nibbles[0] !== 4'b10x1 || nibbles[1] !== 4'bz0z0 ||
          nibbles[2] !== 4'(i))
        $fatal(1, "nibbles in round %0d were %b %b %b", i, nibbles[0],
               nibbles[1], nibbles[2]);
      nibbles[0] = 4'b0000;

      reals = '{1.5, -0.25};
      if (reals[0] != 1.5 || reals[1] != -0.25)
        $fatal(1, "reals in round %0d were %f %f", i, reals[0], reals[1]);
      reals[0] = 0.0;

      shorts = '{2.5, 0.125};
      if (shorts[0] != 2.5 || shorts[1] != 0.125)
        $fatal(1, "shorts in round %0d were %f %f", i, shorts[0], shorts[1]);
      shorts[1] = 0.0;

      who = (i == 1) ? "second" : "other";
      names = '{"first", who};
      if (names[0] != "first" || names[1] != who)
        $fatal(1, "names in round %0d were \"%s\" \"%s\"", i, names[0],
               names[1]);
      names[0] = {names[0], "!"};

      entries = '{'{1, "one"}, '{i, who}};
      if (entries[0].id !== 1 || entries[0].name != "one" ||
          entries[1].id !== i || entries[1].name != who)
        $fatal(1, "entries in round %0d were %0d \"%s\" %0d \"%s\"", i,
               entries[0].id, entries[0].name, entries[1].id,
               entries[1].name);
      entries[0].name = "changed";

      rows = '{'{1, 2, 3}, '{4, i, 6}};
      if (rows[0][0] !== 1 || rows[0][2] !== 3 || rows[1][0] !== 4 ||
          rows[1][1] !== i || rows[1][2] !== 6)
        $fatal(1, "rows in round %0d were wrong", i);
      rows[0][1] = 0;

      single = '{i + 1};
      single_of_single = '{'{8}};
      if (single[0] !== i + 1 || single_of_single[0][0] !== 8)
        $fatal(1, "one-element arrays in round %0d held %0d and %0d", i,
               single[0], single_of_single[0][0]);
      single_of_single[0][0] = 0;

      if (SumOf('{4, 5, 6}) !== 15)
        $fatal(1, "a pattern argument summed to %0d, expected 15",
               SumOf('{4, 5, 6}));
      if (SumOf('{i, 1, 1}) !== i + 2)
        $fatal(1, "a computed pattern argument summed to %0d, expected %0d",
               SumOf('{i, 1, 1}), i + 2);
    end

    literals <= '{5, 6, 7};
    names <= '{"late", who};
    #1;
    if (literals[0] !== 5 || literals[1] !== 6 || literals[2] !== 7)
      $fatal(1, "a pattern assigned nonblocking left %0d %0d %0d", literals[0],
             literals[1], literals[2]);
    if (names[0] != "late" || names[1] != who)
      $fatal(1, "names assigned nonblocking were \"%s\" \"%s\"", names[0],
             names[1]);
    $display("All checks passed");
  end
endmodule
