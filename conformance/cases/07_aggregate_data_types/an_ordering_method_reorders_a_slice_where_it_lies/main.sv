// An ordering method reorders the elements of an unpacked array (LRM 7.12.2),
// and a slice of one is an unpacked array (LRM 7.4.6), so ordering a slice
// reorders the elements it names where they lie and leaves the others as they
// were, with a `with` clause and without, by `sort`, `rsort` and `reverse`,
// in a fixed-size array, a dynamic array, a dynamic array's element and a
// queue.
module Top;
  typedef int six_t[6];
  typedef int four_t[4];
  six_t a;
  six_t b;
  four_t d[];
  six_t c;
  int q[$];
  int dy[];
  int qk[$];

  initial begin
    a = '{6, 5, 4, 3, 2, 1};
    a[1:4].sort();

    b = '{1, 2, 3, 4, 5, 6};
    b[0:2].rsort() with (item % 3);

    d = new[2];
    d[1] = '{9, 7, 8, 0};
    d[1][0:2].sort();

    c = '{1, 2, 3, 4, 5, 6};
    c[2:4].reverse();

    q = '{5, 4, 3, 2, 1};
    q[1:3].sort();

    dy = '{8, 7, 6, 5};
    dy[1:3].sort();

    qk = '{1, 5, 4, 3, 2};
    qk[1:3].rsort() with (-item);
  end

  final begin
    if (a != six_t'{6, 2, 3, 4, 5, 1})
      $fatal(1, "a sorted slice left %p, expected '{6, 2, 3, 4, 5, 1}", a);
    if (b != six_t'{2, 1, 3, 4, 5, 6})
      $fatal(1, "a slice reverse sorted by its key left %p, expected '{2, 1, 3, 4, 5, 6}",
             b);
    if (d[1] != four_t'{7, 8, 9, 0})
      $fatal(1, "a sorted slice of an element left %p, expected '{7, 8, 9, 0}", d[1]);
    if (c != six_t'{1, 2, 5, 4, 3, 6})
      $fatal(1, "a reversed slice left %p, expected '{1, 2, 5, 4, 3, 6}", c);
    if (q.size() !== 5 || q[0] !== 5 || q[1] !== 2 || q[2] !== 3 || q[3] !== 4 ||
        q[4] !== 1)
      $fatal(1, "a sorted slice of a queue left %p, expected '{5, 2, 3, 4, 1}", q);
    if (dy.size() !== 4 || dy[0] !== 8 || dy[1] !== 5 || dy[2] !== 6 || dy[3] !== 7)
      $fatal(1, "a sorted slice of a dynamic array left %p, expected '{8, 5, 6, 7}", dy);
    if (qk.size() !== 5 || qk[0] !== 1 || qk[1] !== 3 || qk[2] !== 4 || qk[3] !== 5 ||
        qk[4] !== 2)
      $fatal(1, "a queue slice reverse sorted by its key left %p, expected '{1, 3, 4, 5, 2}",
             qk);
    $display("All checks passed");
  end
endmodule
