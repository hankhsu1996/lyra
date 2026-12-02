// An array manipulation method acts on an array of an enumeration as on an
// array of its base type, and on arrays of two enumerations of one base: the
// with clause sees each element at the array's own element type (LRM 7.12),
// and an enumeration's value used in an expression is cast to its base type
// (LRM 6.19.4). An array of the enumeration and an array of the base are told
// apart however a scope orders their declarations, whether they are a
// package's or a module's, and whichever kind of unpacked array they are
// (LRM 7.12.1, 7.12.3, 7.12.5). A locator traverses the array in an unspecified
// order (LRM 7.12.1), so a result of several elements is checked for what it
// holds.
package palette;
  typedef enum {RED, GREEN, BLUE} color_t;

  color_t colors[$] = '{BLUE, RED, BLUE};
  int numbers[$] = '{1, 2, 3};

  function automatic int count_above(int k);
    int found[$] = '{99};
    found = numbers.find with (item > k);
    return found.size();
  endfunction

  function automatic int count_of(color_t c);
    int found[$] = '{99};
    found = colors.find_index with (item == c);
    return found.size();
  endfunction
endpackage

module Top;
  import palette::*;

  typedef enum {LOW, MID, HIGH} level_t;

  color_t cq[$] = '{BLUE, RED, GREEN, BLUE};
  color_t cd[] = '{GREEN, BLUE};
  color_t cf[3] = '{RED, BLUE, GREEN};
  color_t ca[int];
  int nq[$] = '{4, 1, 3, 1};
  int nd[] = '{2, 5};
  int nf[3] = '{3, 9, 6};
  int na[int];
  level_t lq[$] = '{HIGH, LOW, MID};

  int ints[$];
  color_t picked[$];
  level_t levels[$];
  int total;
  int fixed_map[3];

  initial begin
    ca[2] = GREEN;
    ca[9] = RED;
    na[1] = 7;
    na[5] = 2;

    if (count_above(1) !== 2)
      $fatal(1, "a package's find over int counted %0d", count_above(1));
    if (count_of(BLUE) !== 2)
      $fatal(1, "a package's find_index over an enum counted %0d",
             count_of(BLUE));

    ints = '{99};
    ints = nq.find with (item > 2);
    if (ints.size() !== 2 || ints[0] + ints[1] !== 7)
      $fatal(1, "find over int was %p", ints);
    ints = '{99};
    ints = nq.find_index with (item == 1);
    if (ints.size() !== 2 || ints[0] + ints[1] !== 4)
      $fatal(1, "find_index over int was %p", ints);
    ints = '{99};
    ints = nq.find_first with (item < 4);
    if (ints.size() !== 1 || ints[0] !== 1)
      $fatal(1, "find_first over int was %p", ints);
    ints = '{99};
    ints = nq.find_first_index with (item == 3);
    if (ints.size() !== 1 || ints[0] !== 2)
      $fatal(1, "find_first_index over int was %p", ints);
    ints = '{99};
    ints = nq.find_last with (item > 3);
    if (ints.size() !== 1 || ints[0] !== 4)
      $fatal(1, "find_last over int was %p", ints);
    ints = '{99};
    ints = nq.find_last_index with (item == 4);
    if (ints.size() !== 1 || ints[0] !== 0)
      $fatal(1, "find_last_index over int was %p", ints);
    total = -1;
    total = nq.sum with (item * 2);
    if (total !== 18) $fatal(1, "sum with over int was %0d", total);
    total = -1;
    total = nq.product with (item + 1);
    if (total !== 80) $fatal(1, "product with over int was %0d", total);
    total = -1;
    total = nq.and with (item | 8);
    if (total !== 8) $fatal(1, "and with over int was %0d", total);
    total = -1;
    total = nq.or with (item);
    if (total !== 7) $fatal(1, "or with over int was %0d", total);
    total = -1;
    total = nq.xor with (item);
    if (total !== 7) $fatal(1, "xor with over int was %0d", total);
    ints = '{99};
    ints = nq.min with (-item);
    if (ints.size() !== 1 || ints[0] !== 4)
      $fatal(1, "min with over int was %p", ints);
    ints = '{99};
    ints = nq.max with (item * item);
    if (ints.size() !== 1 || ints[0] !== 4)
      $fatal(1, "max with over int was %p", ints);
    ints = '{99, 99, 99};
    ints = nq.unique with (item % 2);
    if (ints.size() !== 2) $fatal(1, "unique with over int was %p", ints);
    ints = '{99};
    ints = nq.unique_index with (item);
    if (ints.size() !== 3)
      $fatal(1, "unique_index with over int was %p", ints);
    ints = '{99};
    ints = nq.map with (item + 1);
    if (ints.size() !== 4 || ints[0] !== 5 || ints[1] !== 2 || ints[2] !== 4 ||
        ints[3] !== 2)
      $fatal(1, "map over int was %p", ints);

    picked = '{GREEN};
    picked = cq.find with (item != RED);
    if (picked.size() !== 3 ||
        int'(picked[0]) + int'(picked[1]) + int'(picked[2]) !== 5)
      $fatal(1, "find over an enum was %p", picked);
    ints = '{99};
    ints = cq.find_index with (item == BLUE);
    if (ints.size() !== 2 || ints[0] + ints[1] !== 3)
      $fatal(1, "find_index over an enum was %p", ints);
    picked = '{RED};
    picked = cq.find_first with (item > RED);
    if (picked.size() !== 1 || picked[0] !== BLUE)
      $fatal(1, "find_first over an enum was %p", picked);
    ints = '{99};
    ints = cq.find_first_index with (item == GREEN);
    if (ints.size() !== 1 || ints[0] !== 2)
      $fatal(1, "find_first_index over an enum was %p", ints);
    picked = '{RED};
    picked = cq.find_last with (item < BLUE);
    if (picked.size() !== 1 || picked[0] !== GREEN)
      $fatal(1, "find_last over an enum was %p", picked);
    ints = '{99};
    ints = cq.find_last_index with (item == RED);
    if (ints.size() !== 1 || ints[0] !== 1)
      $fatal(1, "find_last_index over an enum was %p", ints);
    total = -1;
    total = cq.sum with (int'(item));
    if (total !== 5) $fatal(1, "sum with over an enum was %0d", total);
    total = -1;
    total = cq.product with (item + 1);
    if (total !== 18) $fatal(1, "product with over an enum was %0d", total);
    total = -1;
    total = cq.and with (item + 1);
    if (total !== 0) $fatal(1, "and with over an enum was %0d", total);
    total = -1;
    total = cq.or with (int'(item));
    if (total !== 3) $fatal(1, "or with over an enum was %0d", total);
    total = -1;
    total = cq.xor with (int'(item));
    if (total !== 1) $fatal(1, "xor with over an enum was %0d", total);
    picked = '{GREEN};
    picked = cq.min with (int'(item));
    if (picked.size() !== 1 || picked[0] !== RED)
      $fatal(1, "min with over an enum was %p", picked);
    picked = '{GREEN};
    picked = cq.max with (int'(item));
    if (picked.size() !== 1 || picked[0] !== BLUE)
      $fatal(1, "max with over an enum was %p", picked);
    picked = '{GREEN};
    picked = cq.unique with (item);
    if (picked.size() !== 3)
      $fatal(1, "unique with over an enum was %p", picked);
    ints = '{99};
    ints = cq.unique_index with (item);
    if (ints.size() !== 3)
      $fatal(1, "unique_index with over an enum was %p", ints);
    ints = '{99};
    ints = cq.map with (int'(item) * 10);
    if (ints.size() !== 4 || ints[0] !== 20 || ints[1] !== 0 ||
        ints[2] !== 10 || ints[3] !== 20)
      $fatal(1, "map over an enum was %p", ints);

    levels = '{MID};
    levels = lq.find with (item != MID);
    if (levels.size() !== 2 || int'(levels[0]) + int'(levels[1]) !== 2)
      $fatal(1, "find over a second enum of one base was %p", levels);
    total = -1;
    total = lq.sum with (int'(item));
    if (total !== 3)
      $fatal(1, "sum with over a second enum of one base was %0d", total);

    ints = '{99};
    ints = nd.find with (item > 3);
    if (ints.size() !== 1 || ints[0] !== 5)
      $fatal(1, "find over a dynamic array of int was %p", ints);
    ints = '{99};
    ints = cd.find_index with (item == BLUE);
    if (ints.size() !== 1 || ints[0] !== 1)
      $fatal(1, "find_index over a dynamic array of an enum was %p", ints);
    ints = '{99};
    ints = nf.find with (item > 5);
    if (ints.size() !== 2 || ints[0] + ints[1] !== 15)
      $fatal(1, "find over a fixed-size array of int was %p", ints);
    picked = '{RED};
    picked = cf.find_first with (item == GREEN);
    if (picked.size() !== 1 || picked[0] !== GREEN)
      $fatal(1, "find_first over a fixed-size array of an enum was %p", picked);
    fixed_map = '{99, 99, 99};
    fixed_map = cf.map with (int'(item) + 1);
    if (fixed_map[0] !== 1 || fixed_map[1] !== 3 || fixed_map[2] !== 2)
      $fatal(1, "map over a fixed-size array of an enum was %p", fixed_map);
    ints = '{99};
    ints = na.find_index with (item > 5);
    if (ints.size() !== 1 || ints[0] !== 1)
      $fatal(1, "find_index over an associative array of int was %p", ints);
    picked = '{BLUE};
    picked = ca.find with (item == RED);
    if (picked.size() !== 1 || picked[0] !== RED)
      $fatal(1, "find over an associative array of an enum was %p", picked);

    ints = '{99};
    ints = nf;
    if (ints.size() !== 3 || ints[1] !== 9)
      $fatal(1, "a fixed-size array of int assigned to a queue was %p", ints);
    picked = '{GREEN};
    picked = cf;
    if (picked.size() !== 3 || picked[1] !== BLUE)
      $fatal(1, "a fixed-size array of an enum assigned to a queue was %p",
             picked);

    $display("All checks passed");
  end
endmodule
