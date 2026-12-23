// Two queues are of equivalent types when their elements are, whatever bound
// each was declared with (LRM 6.22.2), so they compare as any two values of
// equivalent aggregate types do (LRM 11.2.2): equal where they hold equal
// elements in the same order. That holds for `==`, `!=` and `===`, and for a
// queue that is a member of a structure, an element of an array of queues, or an
// element of a queue of queues.
module Top;
  typedef int wide_q [$:4];
  typedef int narrow_q [$:1];
  typedef struct {
    int id;
    narrow_q held;
  } holder_t;

  int free_q [$] = '{1, 2};
  wide_q wide = '{1, 2};
  narrow_q narrow = '{1, 2};
  wide_q longer = '{1, 2, 3};
  holder_t holder = '{7, '{1, 2}};
  narrow_q narrow_rows [2] = '{'{1}, '{2, 3}};
  wide_q wide_rows [2] = '{'{1}, '{2, 3}};
  narrow_q narrow_of_narrow [$:3] = '{'{1}, '{2, 3}};
  int free_of_free [$][$] = '{'{1}, '{2, 3}};

  initial begin
    if (!(narrow == free_q)) $fatal(1, "a bounded queue differs from an unbounded one");
    if (!(free_q == narrow)) $fatal(1, "an unbounded queue differs from a bounded one");
    if (!(wide == narrow)) $fatal(1, "queues of two bounds differ");
    if (wide != narrow) $fatal(1, "queues of two bounds are unequal");
    if (!(wide === narrow)) $fatal(1, "queues of two bounds are not identical");
    if (longer == narrow) $fatal(1, "a longer queue equals a shorter one");
    if (!(longer != free_q)) $fatal(1, "a longer queue is not unequal to a shorter one");

    if (!(holder.held == wide)) $fatal(1, "a structure's queue differs");
    if (!(narrow_rows == wide_rows)) $fatal(1, "arrays of queues of two bounds differ");
    if (!(narrow_of_narrow == free_of_free))
      $fatal(1, "queues of queues of two bounds differ");

    wide_rows[1][0] = 9;
    free_of_free[1].push_back(4);
    if (narrow_rows == wide_rows) $fatal(1, "arrays holding different elements are equal");
    if (narrow_of_narrow == free_of_free)
      $fatal(1, "queues of queues of different lengths are equal");
    $display("All checks passed");
  end
endmodule
