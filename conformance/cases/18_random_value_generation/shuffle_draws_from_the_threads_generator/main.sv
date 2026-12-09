// Random stability covers the shuffle() array method (LRM 18.14): the values
// it draws come from the generator of the thread that calls it and do not
// depend on the order threads run in (LRM 18.14.2), and a thread's generator
// can be seeded by hand (LRM 18.14.1, 18.13.3). So a thread that seeds itself
// alike before shuffling each of two arrays holding the same elements puts
// both in the same order, for a fixed-size array, a dynamic array, a queue and
// an array of strings; and two forked threads that each seed themselves alike
// shuffle two such arrays alike, whichever of them runs first.
module Top;
  int fixed_a[10];
  int fixed_b[10];
  int dynamic_a[];
  int dynamic_b[];
  int queue_a[$];
  int queue_b[$];
  string texts_a[$];
  string texts_b[$];
  int left[];
  int right[];

  function automatic bit same_order(int a[$], int b[$]);
    if (a.size() != b.size()) return 0;
    foreach (a[i]) if (a[i] !== b[i]) return 0;
    return 1;
  endfunction

  initial begin
    process self_handle;
    self_handle = process::self();
    for (int i = 0; i < 10; i++) begin
      fixed_a[i] = i;
      fixed_b[i] = i;
    end
    dynamic_a = '{11, 12, 13, 14, 15, 16, 17, 18, 19};
    dynamic_b = dynamic_a;
    queue_a = '{21, 22, 23, 24, 25, 26, 27, 28};
    queue_b = queue_a;
    texts_a = '{"a", "b", "c", "d", "e", "f", "g"};
    texts_b = texts_a;
    left = '{31, 32, 33, 34, 35, 36, 37, 38, 39, 40};
    right = left;

    self_handle.srandom(5);
    fixed_a.shuffle();
    self_handle.srandom(5);
    fixed_b.shuffle();

    self_handle.srandom(6);
    dynamic_a.shuffle();
    self_handle.srandom(6);
    dynamic_b.shuffle();

    self_handle.srandom(7);
    queue_a.shuffle();
    self_handle.srandom(7);
    queue_b.shuffle();

    self_handle.srandom(8);
    texts_a.shuffle();
    self_handle.srandom(8);
    texts_b.shuffle();

    fork
      begin
        process::self().srandom(9);
        #1;
        left.shuffle();
      end
      begin
        process::self().srandom(9);
        right.shuffle();
      end
    join
  end

  final begin
    if (!same_order(fixed_a, fixed_b))
      $fatal(1, "fixed-size arrays shuffled from one seed held %p and %p", fixed_a,
             fixed_b);
    if (!same_order(dynamic_a, dynamic_b))
      $fatal(1, "dynamic arrays shuffled from one seed held %p and %p", dynamic_a,
             dynamic_b);
    if (!same_order(queue_a, queue_b))
      $fatal(1, "queues shuffled from one seed held %p and %p", queue_a, queue_b);
    if (texts_a.size() != texts_b.size())
      $fatal(1, "arrays of strings shuffled from one seed held %p and %p", texts_a,
             texts_b);
    foreach (texts_a[i])
      if (texts_a[i] != texts_b[i])
        $fatal(1, "arrays of strings shuffled from one seed held %p and %p", texts_a,
               texts_b);
    if (!same_order(left, right))
      $fatal(1, "two threads seeded alike shuffled %p and %p", left, right);
    $display("All checks passed");
  end
endmodule
