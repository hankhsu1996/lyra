// shuffle() randomizes the order of the elements of an unpacked array that is
// not associative (LRM 7.12.2): afterwards the array holds the elements it held,
// as many of each and no others, in an order the standard does not fix, so
// every check here holds under any order. An array of no elements or of one is
// left as it was. That holds of a fixed-size array, a dynamic array, a queue
// and a bounded queue; of elements that are 2-state and 4-state integral
// values, wide vectors, reals, strings, class handles, structures and arrays
// themselves; of an array reached as a module variable, an automatic variable,
// a class property, a `ref` argument, an element of another array, a member of
// a structure or an untagged union, a slice, which reorders only the elements
// it names (LRM 7.4.6), and another instance's variable by hierarchical name;
// and of a shuffle in a static initializer's function, a forked thread, a
// class method and a final procedure.
module Child;
  int values[$] = '{41, 42, 43, 44, 45};
endmodule

module Top;
  class Item;
    int id;
    function new(int id);
      this.id = id;
    endfunction
  endclass

  class Bag;
    int held[$] = '{5, 6, 7, 8};
    function void mix();
      held.shuffle();
    endfunction
  endclass

  typedef struct {
    string name;
    int weight;
  } entry_t;
  typedef struct {
    int inner[4];
  } holder_t;
  typedef union {
    int lanes[4];
    bit [127:0] flat;
  } lanes_t;

  Child child();

  int fixed_ints[8];
  int dynamic_ints[];
  int queue_ints[$];
  int bounded[$:5];
  logic [3:0] nibbles[6];
  bit [99:0] wide[5];
  real reals[];
  string texts[];
  Item items[$];
  entry_t entries[4];
  int rows[3][2];
  int ragged[][];
  int none_dynamic[];
  int none_queue[$];
  int one[$];
  int sliced[8];
  int outer[2][5];
  holder_t holder;
  lanes_t lanes;
  int by_ref[];
  int forked[];
  int in_final[$];
  Bag bag;
  int automatic_sum;

  // An initializer calling a function that shuffles; it reads no other
  // initializer.
  int initialized_sum = shuffled_sum();

  function automatic int shuffled_sum();
    int local_values[] = '{1, 2, 3, 4, 5, 6};
    local_values.shuffle();
    return local_values.sum();
  endfunction

  function automatic int shuffled_local();
    int local_values[$] = '{10, 20, 30, 40};
    local_values.shuffle();
    if (!same_ints(local_values, '{10, 20, 30, 40})) return -1;
    return local_values.sum();
  endfunction

  task automatic shuffle_through(ref int xs[]);
    xs.shuffle();
  endtask

  // Whether `got` holds the elements `want` does, as many of each, in any
  // order.
  function automatic bit same_ints(int got[$], int want[$]);
    if (got.size() != want.size()) return 0;
    got.sort();
    want.sort();
    for (int i = 0; i < got.size(); i++) if (got[i] !== want[i]) return 0;
    return 1;
  endfunction

  function automatic bit same_strings(string got[$], string want[$]);
    if (got.size() != want.size()) return 0;
    got.sort();
    want.sort();
    for (int i = 0; i < got.size(); i++) if (got[i] != want[i]) return 0;
    return 1;
  endfunction

  function automatic bit same_reals(real got[$], real want[$]);
    if (got.size() != want.size()) return 0;
    got.sort();
    want.sort();
    for (int i = 0; i < got.size(); i++) if (got[i] != want[i]) return 0;
    return 1;
  endfunction

  function automatic bit same_wide(bit [99:0] got[$], bit [99:0] want[$]);
    if (got.size() != want.size()) return 0;
    got.sort();
    want.sort();
    for (int i = 0; i < got.size(); i++) if (got[i] !== want[i]) return 0;
    return 1;
  endfunction

  // How many elements of `got` are identical to `value`, x and z included.
  function automatic int count_nibble(logic [3:0] got[6], logic [3:0] value);
    int count = 0;
    foreach (got[i]) if (got[i] === value) count++;
    return count;
  endfunction

  initial begin
    fixed_ints = '{8, 7, 6, 5, 4, 3, 2, 1};
    dynamic_ints = '{-3, 0, 3, 3, 9};
    queue_ints = '{100, 200, 300, 400, 500, 600, 700};
    bounded = '{1, 1, 2, 3, 5, 8};
    nibbles = '{4'h1, 4'hx, 4'hz, 4'h1, 4'b10x1, 4'hf};
    wide = '{100'd1, {100{1'b1}}, 100'd1 << 99, 100'd12345, 100'd0};
    reals = '{0.5, -1.25, 3.0, 1.0e10};
    texts = '{"a", "a string long enough to own its storage, kept whole",
              "", "zz"};
    for (int i = 0; i < 5; i++) begin
      Item made;
      made = new(i * 10);
      items.push_back(made);
    end
    entries = '{'{"one", 1}, '{"two", 2}, '{"three", 3}, '{"four", 4}};
    rows = '{'{1, 2}, '{3, 4}, '{5, 6}};
    ragged = new[3];
    ragged[0] = '{1};
    ragged[1] = '{2, 2};
    ragged[2] = '{3, 3, 3};
    none_dynamic = new[0];
    one = '{77};
    sliced = '{0, 1, 2, 3, 4, 5, 6, 7};
    outer[1] = '{9, 8, 7, 6, 5};
    holder.inner = '{11, 12, 13, 14};
    lanes.lanes = '{21, 22, 23, 24};
    by_ref = '{31, 32, 33};
    bag = new();

    fixed_ints.shuffle();
    dynamic_ints.shuffle();
    queue_ints.shuffle();
    bounded.shuffle();
    nibbles.shuffle();
    wide.shuffle();
    reals.shuffle();
    texts.shuffle();
    items.shuffle();
    entries.shuffle();
    rows.shuffle();
    ragged.shuffle();
    none_dynamic.shuffle();
    none_queue.shuffle();
    one.shuffle();
    sliced[2:5].shuffle();
    outer[1].shuffle();
    holder.inner.shuffle();
    lanes.lanes.shuffle();
    child.values.shuffle();
    shuffle_through(by_ref);
    bag.mix();
    automatic_sum = shuffled_local();

    fork
      begin
        forked = '{51, 52, 53, 54};
        #1;
        forked.shuffle();
      end
    join
  end

  final begin
    int seen[$];
    string names[$];
    bit row_seen[3];
    in_final = '{61, 62, 63};
    in_final.shuffle();

    if (!same_ints(fixed_ints, '{1, 2, 3, 4, 5, 6, 7, 8}))
      $fatal(1, "a fixed-size array shuffled held %p", fixed_ints);
    if (!same_ints(dynamic_ints, '{-3, 0, 3, 3, 9}))
      $fatal(1, "a dynamic array shuffled held %p", dynamic_ints);
    if (!same_ints(queue_ints, '{100, 200, 300, 400, 500, 600, 700}))
      $fatal(1, "a queue shuffled held %p", queue_ints);
    if (!same_ints(bounded, '{1, 1, 2, 3, 5, 8}))
      $fatal(1, "a bounded queue shuffled held %p", bounded);

    if (count_nibble(nibbles, 4'h1) != 2 || count_nibble(nibbles, 4'hx) != 1 ||
        count_nibble(nibbles, 4'hz) != 1 || count_nibble(nibbles, 4'b10x1) != 1 ||
        count_nibble(nibbles, 4'hf) != 1)
      $fatal(1, "an array of 4-state values shuffled held %p", nibbles);
    if (!same_wide(wide, '{100'd1, {100{1'b1}}, 100'd1 << 99, 100'd12345, 100'd0}))
      $fatal(1, "an array of wide vectors shuffled held %p", wide);
    if (!same_reals(reals, '{0.5, -1.25, 3.0, 1.0e10}))
      $fatal(1, "an array of reals shuffled held %p", reals);
    if (!same_strings(texts, '{"a", "a string long enough to own its storage, kept whole",
                               "", "zz"}))
      $fatal(1, "an array of strings shuffled held %p", texts);

    if (items.size() != 5) $fatal(1, "a queue of handles shuffled held %0d", items.size());
    foreach (items[i]) seen.push_back(items[i].id);
    if (!same_ints(seen, '{0, 10, 20, 30, 40}))
      $fatal(1, "a queue of handles shuffled named the objects %p", seen);

    seen.delete();
    foreach (entries[i]) begin
      seen.push_back(entries[i].weight);
      names.push_back(entries[i].name);
      if (entries[i].name != (entries[i].weight == 1 ? "one" :
                              entries[i].weight == 2 ? "two" :
                              entries[i].weight == 3 ? "three" : "four"))
        $fatal(1, "a structure shuffled came apart: %p", entries[i]);
    end
    if (!same_ints(seen, '{1, 2, 3, 4}) ||
        !same_strings(names, '{"one", "two", "three", "four"}))
      $fatal(1, "an array of structures shuffled held %p", entries);

    foreach (rows[i]) begin
      if (rows[i][1] !== rows[i][0] + 1 || rows[i][0] % 2 !== 1 || rows[i][0] > 5)
        $fatal(1, "an array of arrays shuffled held the row %p", rows[i]);
      row_seen[rows[i][0] / 2] = 1;
    end
    foreach (row_seen[i])
      if (!row_seen[i]) $fatal(1, "an array of arrays shuffled held %p", rows);

    if (ragged.size() != 3) $fatal(1, "an array of dynamic arrays shuffled held %p", ragged);
    seen.delete();
    foreach (ragged[i]) begin
      seen.push_back(ragged[i].size());
      foreach (ragged[i][j])
        if (ragged[i][j] !== ragged[i].size())
          $fatal(1, "an array of dynamic arrays shuffled held %p", ragged);
    end
    if (!same_ints(seen, '{1, 2, 3}))
      $fatal(1, "an array of dynamic arrays shuffled held %p", ragged);

    if (none_dynamic.size() != 0 || none_queue.size() != 0)
      $fatal(1, "an array of no elements shuffled held %p and %p", none_dynamic,
             none_queue);
    if (one.size() != 1 || one[0] !== 77)
      $fatal(1, "an array of one element shuffled held %p", one);

    if (sliced[0] !== 0 || sliced[1] !== 1 || sliced[6] !== 6 || sliced[7] !== 7)
      $fatal(1, "a shuffled slice changed an element outside it: %p", sliced);
    if (!same_ints(sliced[2:5], '{2, 3, 4, 5}))
      $fatal(1, "a shuffled slice held %p", sliced);
    if (!same_ints(outer[1], '{5, 6, 7, 8, 9}))
      $fatal(1, "an element of an array shuffled held %p", outer[1]);
    if (!same_ints(holder.inner, '{11, 12, 13, 14}))
      $fatal(1, "a member of a structure shuffled held %p", holder.inner);
    if (!same_ints(lanes.lanes, '{21, 22, 23, 24}))
      $fatal(1, "a member of a union shuffled held %p", lanes.lanes);
    if (!same_ints(child.values, '{41, 42, 43, 44, 45}))
      $fatal(1, "another instance's array shuffled held %p", child.values);
    if (!same_ints(by_ref, '{31, 32, 33}))
      $fatal(1, "an array shuffled through a ref argument held %p", by_ref);
    if (!same_ints(bag.held, '{5, 6, 7, 8}))
      $fatal(1, "a property shuffled by its method held %p", bag.held);
    if (automatic_sum !== 100)
      $fatal(1, "an automatic array shuffled summed to %0d, expected 100", automatic_sum);
    if (initialized_sum !== 21)
      $fatal(1, "an initializer's shuffled array summed to %0d, expected 21",
             initialized_sum);
    if (!same_ints(forked, '{51, 52, 53, 54}))
      $fatal(1, "an array shuffled in a forked thread held %p", forked);
    if (!same_ints(in_final, '{61, 62, 63}))
      $fatal(1, "an array shuffled in a final procedure held %p", in_final);
    $display("All checks passed");
  end
endmodule
