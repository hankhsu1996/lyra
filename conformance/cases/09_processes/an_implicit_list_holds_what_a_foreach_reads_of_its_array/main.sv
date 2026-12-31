// The implicit list of an always_comb holds what is read within the block (LRM
// 9.2.2.2.1). A foreach loop goes over the indices of the array it names (LRM
// 12.7.3), and reads none of its elements. The type of an array of fixed size
// gives its indices, so a loop over one reads nothing of the array, and a
// change of an element does not run the block. A queue, a dynamic array, an
// associative array and a string have the indices the program gives them, so
// the block runs again when those change, as it does for one inside an array of
// fixed size. A dimension whose loop variable is left out is not gone over, so
// a queue in that place gives the loop none of its indices. An element the body
// reads is on the list like any other.
module Top;
  int fixed [4] = '{default: 0};
  logic [3:0][1:0] packed_bits = 0;
  int queue [$] = '{1, 2};
  int dynamic [] = new [2];
  int keyed [int];
  string text = "ab";
  int inner [2][$];
  int skipped [$][4];
  int summed [3] = '{default: 0};

  int n_fixed = 0, n_packed = 0, n_skipped = 0;
  int indices_fixed, indices_packed, indices_queue, indices_dynamic;
  int indices_keyed, indices_text, indices_inner, indices_skipped, sum;

  always_comb begin
    n_fixed++;
    indices_fixed = 0;
    foreach (fixed[i]) indices_fixed++;
  end

  always_comb begin
    n_packed++;
    indices_packed = 0;
    foreach (packed_bits[i, j]) indices_packed++;
  end

  always_comb begin
    indices_queue = 0;
    foreach (queue[i]) indices_queue++;
  end

  always_comb begin
    indices_dynamic = 0;
    foreach (dynamic[i]) indices_dynamic++;
  end

  always_comb begin
    indices_keyed = 0;
    foreach (keyed[i]) indices_keyed++;
  end

  always_comb begin
    indices_text = 0;
    foreach (text[i]) indices_text++;
  end

  always_comb begin
    indices_inner = 0;
    foreach (inner[i, j]) indices_inner++;
  end

  always_comb begin
    n_skipped++;
    indices_skipped = 0;
    foreach (skipped[, j]) indices_skipped++;
  end

  always_comb begin
    sum = 0;
    foreach (summed[i]) sum += summed[i];
  end

  int before_fixed, before_packed, before_skipped;
  initial begin
    #1;
    before_fixed = n_fixed;
    before_packed = n_packed;
    before_skipped = n_skipped;
    fixed[1] = 5;
    packed_bits = '1;
    queue.push_back(3);
    dynamic = new [5];
    keyed[7] = 1;
    text = "abcd";
    inner[1].push_back(4);
    skipped.push_back('{default: 0});
    summed[2] = 6;
    #1;
    if (n_fixed !== before_fixed)
      $fatal(1, "a change of an element ran a loop over the indices %0d times",
             n_fixed - before_fixed);
    if (n_packed !== before_packed)
      $fatal(1, "a change of bits ran a loop over the indices %0d times",
             n_packed - before_packed);
    if (n_skipped !== before_skipped)
      $fatal(1, "a queue in a dimension left out ran the loop %0d times",
             n_skipped - before_skipped);
    if (indices_fixed !== 4 || indices_packed !== 8)
      $fatal(1, "the loops of fixed size counted %0d and %0d, expected 4 and 8",
             indices_fixed, indices_packed);
    if (indices_queue !== 3)
      $fatal(1, "the queue had %0d indices, expected 3", indices_queue);
    if (indices_dynamic !== 5)
      $fatal(1, "the dynamic array had %0d indices, expected 5",
             indices_dynamic);
    if (indices_keyed !== 1)
      $fatal(1, "the associative array had %0d indices, expected 1",
             indices_keyed);
    if (indices_text !== 4)
      $fatal(1, "the string had %0d indices, expected 4", indices_text);
    if (indices_inner !== 1)
      $fatal(1, "the queues of an array had %0d indices, expected 1",
             indices_inner);
    if (sum !== 6) $fatal(1, "the sum of the elements was %0d, expected 6", sum);
    $display("All checks passed");
  end
endmodule
