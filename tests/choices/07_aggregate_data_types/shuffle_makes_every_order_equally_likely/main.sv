// shuffle() randomizes the order of an array's elements (LRM 7.12.2), and the
// standard says nothing of how the orders are distributed, nor that a shuffle
// moves anything at all. Lyra's choice: every order of the elements is equally
// likely, each shuffle drawing from the calling thread's generator. So, from a
// fixed seed, shuffling three elements twenty-four thousand times gives each of
// the six orders close to four thousand times, for a fixed-size array, a
// dynamic array and a queue, and a shuffle of twenty elements leaves them in
// another order. The margin is narrow enough that a shuffle drawing each swap
// from the whole array, whose orders come 4 or 5 times in 27, fails it.
module Top;
  int fixed_array[3];
  int dynamic_array[];
  int queue[$];
  int long_array[20];
  int fixed_counts[9];
  int dynamic_counts[9];
  int queue_counts[9];

  // Which order three elements holding 0, 1 and 2 are in, as one number of
  // the six 1, 2, 3, 5, 6 and 7.
  function automatic int order_of(int got[$]);
    return got[0] * 3 + got[1];
  endfunction

  function automatic bit even(int counts[9]);
    foreach (counts[i]) begin
      if (i == 0 || i == 4 || i == 8) begin
        if (counts[i] != 0) return 0;
      end else if (counts[i] < 3750 || counts[i] > 4250) begin
        return 0;
      end
    end
    return 1;
  endfunction

  initial begin
    bit moved;
    moved = 0;
    process::self().srandom(1);
    for (int n = 0; n < 24000; n++) begin
      fixed_array = '{0, 1, 2};
      fixed_array.shuffle();
      fixed_counts[order_of(fixed_array)]++;
      dynamic_array = '{0, 1, 2};
      dynamic_array.shuffle();
      dynamic_counts[order_of(dynamic_array)]++;
      queue = '{0, 1, 2};
      queue.shuffle();
      queue_counts[order_of(queue)]++;
    end
    if (!even(fixed_counts))
      $fatal(1, "a fixed-size array's orders came %p times", fixed_counts);
    if (!even(dynamic_counts))
      $fatal(1, "a dynamic array's orders came %p times", dynamic_counts);
    if (!even(queue_counts))
      $fatal(1, "a queue's orders came %p times", queue_counts);

    foreach (long_array[i]) long_array[i] = i;
    long_array.shuffle();
    foreach (long_array[i]) if (long_array[i] != i) moved = 1;
    if (!moved) $fatal(1, "twenty elements shuffled kept their order");
    $display("All checks passed");
  end
endmodule
