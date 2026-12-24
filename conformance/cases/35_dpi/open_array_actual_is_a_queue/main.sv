// A queue is an actual of an open array formal as it is of a dynamic array one
// (LRM 7.7), so it crosses at the size it has as the call begins, its elements
// numbered from 0 (LRM 7.10), and the value the foreign side leaves in an
// `inout` one is the queue's after the call, at that size (Annex H.12). A queue
// may stand under a dimension of another array or over one, a bounded queue
// keeps its bound, and a slice of a queue is a queue (LRM 7.10.1).
module Top;
  import "DPI-C" function int digits_of(input int a[]);
  import "DPI-C" function int rows_of(input int a[][]);
  import "DPI-C" function int pairs_of(input int a[][2]);
  import "DPI-C" function void doubled(inout int a[]);
  import "DPI-C" function void rows_doubled(inout int a[][]);

  typedef struct {
    int x;
    int y;
  } point_t;
  import "DPI-C" function int points_of(input point_t p[]);
  import "DPI-C" function int vectors_of(input bit [] v[]);
  import "DPI-C" task tell_digits(input int a[], output int told);

  int q[$];
  int none[$];
  int bounded[$:2];
  int of_pairs[$][2];
  int of_queues[2][$];
  int nested[$][$];
  point_t points[$];
  bit [39:0] wide[$];
  int told;

  task automatic expect_digits(string what, int answer, int expected);
    if (answer !== expected)
      $fatal(1, "%s crossed as %0d, expected %0d", what, answer, expected);
  endtask

  initial begin
    q = '{1, 2, 3};
    q.push_front(4);
    expect_digits("a queue", digits_of(q), 44123);
    expect_digits("a slice of a queue", digits_of(q[1:2]), 212);
    expect_digits("a queue with no element", digits_of(none), 0);

    void'(q.pop_front());
    doubled(q);
    if (q.size() !== 3 || q[0] !== 2 || q[1] !== 4 || q[2] !== 6)
      $fatal(1, "a queue came back as %p, expected '{2, 4, 6}", q);
    q.push_back(7);
    if (q.size() !== 4 || q[3] !== 7)
      $fatal(1, "a queue written back grew to %p", q);
    doubled(none);
    if (none.size() !== 0)
      $fatal(1, "an empty queue came back holding %0d", none.size());

    bounded = '{1, 2};
    doubled(bounded);
    bounded.push_back(5);
    bounded.push_front(9);
    if (bounded.size() !== 3 || bounded[0] !== 9 || bounded[1] !== 2 ||
        bounded[2] !== 4)
      $fatal(1, "a bounded queue is %p, expected '{9, 2, 4}", bounded);

    of_pairs = '{'{1, 2}, '{3, 4}, '{5, 6}};
    expect_digits("a queue of arrays", pairs_of(of_pairs), 32123456);
    of_queues = '{'{1, 2, 3}, '{4, 5, 6}};
    expect_digits("an array of queues", rows_of(of_queues), 23123456);
    nested = '{'{1, 2}, '{3, 4}};
    expect_digits("a queue of queues", rows_of(nested), 221234);
    rows_doubled(nested);
    expect_digits("a queue of queues written back", rows_of(nested), 222468);

    points = '{'{x: 1, y: 2}, '{x: 3, y: 4}};
    expect_digits("a queue of structures", points_of(points), 21234);
    wide = '{40'd5, 40'd6};
    expect_digits("a queue of vectors", vectors_of(wide), 24056);
    tell_digits(bounded, told);
    expect_digits("a queue passed to a task", told, 3924);
    $display("All checks passed");
  end
endmodule
