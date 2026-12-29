// An array of any kind holds elements that are associative arrays, or that hold
// one as a member (LRM 7.4, 7.5, 7.8, 7.10). Each element keeps its own
// entries, which a copy of the array does not share. Such an array is written
// out as a stream of bits, the entries of each element in the order of their
// indices, though an associative array is no destination of one (LRM 6.24.3).
module Top;
  typedef int by_number_t[int];
  typedef int by_name_t[string];
  typedef byte bytes_t[$];
  typedef struct {
    byte tag;
    int entries[int];
  } record_t;

  by_number_t numbers[$];
  by_name_t names[$];
  by_number_t sized[];
  record_t records[$];
  record_t sized_records[];
  by_number_t pairs[$][2];
  by_number_t nested[$][$];
  by_number_t keyed[string][$];

  function automatic int local_sum();
    by_number_t held[$];
    by_number_t copied[$];
    held.push_back('{1: 10, 2: 20});
    copied = held;
    copied[0][1] = 100;
    held.push_back(copied[0]);
    return held[0][1] + held[0][2] + held[1][1];
  endfunction

  initial begin
    by_number_t copied[$];
    by_number_t pair[2];
    by_number_t inner[$];
    record_t one;
    bytes_t stream;

    numbers.push_back('{7: 70, 3: 30});
    numbers.push_back('{5: 50});
    copied = numbers;
    copied[0][3] = 33;
    numbers[1][6] = 60;
    if (numbers.size() !== 2 || numbers[0].num() !== 2 ||
        numbers[0][3] !== 30 || numbers[0][7] !== 70 ||
        numbers[1].num() !== 2 || numbers[1][5] !== 50 || numbers[1][6] !== 60)
      $fatal(1, "a queue of associative arrays read as %p", numbers);
    if (copied[0][3] !== 33 || copied[1].num() !== 1 || copied == numbers)
      $fatal(1, "a copy of the queue read as %p", copied);

    names.push_back('{"a": 1});
    names[0]["b"] = 2;
    if (names[0].num() !== 2 || names[0]["a"] !== 1 || names[0]["b"] !== 2)
      $fatal(1, "a queue of arrays indexed by string read as %p", names);

    sized = new[2];
    sized[1][4] = 40;
    sized = new[3](sized);
    if (sized.size() !== 3 || sized[0].num() !== 0 || sized[1][4] !== 40 ||
        sized[2].num() !== 0)
      $fatal(1, "a dynamic array of associative arrays read as %p", sized);

    one.tag = 8'h11;
    one.entries[9] = 90;
    records.push_back(one);
    one.entries[9] = 91;
    records.push_back(one);
    if (records[0].entries[9] !== 90 || records[1].entries[9] !== 91)
      $fatal(1, "a queue of structures read as %p", records);

    sized_records = new[2];
    sized_records[1].entries[2] = 22;
    if (sized_records[0].entries.num() !== 0 ||
        sized_records[1].entries[2] !== 22)
      $fatal(1, "a dynamic array of structures read as %p", sized_records);

    pair[1][8] = 80;
    pairs.push_back(pair);
    if (pairs[0][0].num() !== 0 || pairs[0][1][8] !== 80)
      $fatal(1, "a queue of fixed-size arrays read as %p", pairs);

    inner.push_back('{1: 12});
    nested.push_back(inner);
    keyed["k"] = inner;
    inner[0][1] = 13;
    if (nested[0][0][1] !== 12 || keyed["k"][0][1] !== 12)
      $fatal(1, "a queue of queues read as %p, one by key as %p", nested,
             keyed);

    if (local_sum() !== 130)
      $fatal(1, "queues of an automatic function summed to %0d, expected 130",
             local_sum());

    if ($bits(numbers) !== 128)
      $fatal(1, "four entries of 32 bits took %0d bits", $bits(numbers));
    stream = bytes_t'(numbers);
    if (stream.size() !== 16 || stream[3] !== 30 || stream[7] !== 70 ||
        stream[11] !== 50 || stream[15] !== 60)
      $fatal(1, "the queue was written out as %p", stream);
    stream = {>>{records}};
    if (stream.size() !== 10 || stream[0] !== 8'h11 || stream[4] !== 90 ||
        stream[5] !== 8'h11 || stream[9] !== 91)
      $fatal(1, "the queue of structures was written out as %p", stream);
    $display("All checks passed");
  end
endmodule
