// A method that changes its object changes a variable: `str.putc(j, x)` is
// `str[j] = x` (LRM 6.16.2), and each queue method leaves the queue variable
// holding what an assignment to it would (LRM 7.10.4). A property of the object
// a handle reaches is such a variable (LRM 8.4) whatever yields the handle, so a
// method changing a property reached through a handle a function returns
// changes the property in that object, and the function runs once.
module Top;
  class Owner;
    int q[$];
    int d[];
    int f[3];
    int a[int];
    string s;
  endclass

  Owner owner;
  int calls;

  function automatic Owner go();
    calls = calls + 1;
    return owner;
  endfunction

  int popped;
  int on_pop;
  int on_push;
  int on_insert;
  int on_delete_at;
  int on_sort;
  int on_rsort_with;
  int on_shuffle;
  int on_dynamic_reverse;
  int on_dynamic_delete;
  int on_fixed_sort;
  int on_associative_delete;
  int on_string;
  int queue_seen[$];
  int dynamic_seen[];
  int fixed_seen[3];
  int associative_count;
  bit associative_kept;
  string string_seen;
  int shuffled_sum;
  int shuffled_count;

  initial begin
    // Every target starts at a value its own check rejects, so a check that
    // never ran cannot pass as one that answered correctly.
    popped = -1;
    on_pop = -1;
    on_push = -1;
    on_insert = -1;
    on_delete_at = -1;
    on_sort = -1;
    on_rsort_with = -1;
    on_shuffle = -1;
    on_dynamic_reverse = -1;
    on_dynamic_delete = -1;
    on_fixed_sort = -1;
    on_associative_delete = -1;
    on_string = -1;
    associative_count = -1;
    shuffled_sum = -1;
    shuffled_count = -1;

    owner = new;
    owner.q = '{3, 1, 2};
    owner.d = '{4, 5, 6};
    owner.f = '{9, 7, 8};
    owner.a[5] = 50;
    owner.a[7] = 70;
    owner.s = "abc";

    calls = 0;
    popped = go().q.pop_front();
    on_pop = calls;
    calls = 0;
    go().q.push_back(4);
    on_push = calls;
    calls = 0;
    go().q.insert(0, 0);
    on_insert = calls;
    calls = 0;
    go().q.delete(1);
    on_delete_at = calls;
    calls = 0;
    go().q.sort();
    on_sort = calls;
    calls = 0;
    go().q.rsort() with (-item);
    on_rsort_with = calls;
    queue_seen = owner.q;

    calls = 0;
    go().q.shuffle();
    on_shuffle = calls;
    shuffled_sum = owner.q.sum();
    shuffled_count = owner.q.size();

    calls = 0;
    go().d.reverse();
    on_dynamic_reverse = calls;
    dynamic_seen = owner.d;
    calls = 0;
    go().d.delete();
    on_dynamic_delete = calls;

    calls = 0;
    go().f.sort();
    on_fixed_sort = calls;
    fixed_seen = owner.f;

    calls = 0;
    go().a.delete(5);
    on_associative_delete = calls;
    associative_count = owner.a.num();
    associative_kept = owner.a.exists(7);

    calls = 0;
    go().s.putc(0, "z");
    string_seen = owner.s;
    go().s.itoa(42);
    on_string = calls;
  end

  final begin
    if (popped !== 3) $fatal(1, "go().q.pop_front() was %0d, expected 3", popped);
    if (on_pop !== 1 || on_push !== 1 || on_insert !== 1 || on_delete_at !== 1)
      $fatal(1, "pop_front, push_back, insert, delete ran go() %0d %0d %0d %0d times",
             on_pop, on_push, on_insert, on_delete_at);
    if (on_sort !== 1 || on_rsort_with !== 1 || on_shuffle !== 1)
      $fatal(1, "sort, rsort with, shuffle ran go() %0d %0d %0d times",
             on_sort, on_rsort_with, on_shuffle);
    // '{1, 2} after the pop; then '{1, 2, 4}, '{0, 1, 2, 4}, '{0, 2, 4}, sorted
    // '{0, 2, 4}, and a descending sort by the negated element leaves them
    // ascending.
    if (queue_seen.size() !== 3 || queue_seen[0] !== 0 || queue_seen[1] !== 2 ||
        queue_seen[2] !== 4)
      $fatal(1, "owner.q was %p, expected '{0, 2, 4}", queue_seen);
    if (shuffled_count !== 3 || shuffled_sum !== 6)
      $fatal(1, "owner.q shuffled held %0d elements summing to %0d, expected 3 and 6",
             shuffled_count, shuffled_sum);
    if (on_dynamic_reverse !== 1 || on_dynamic_delete !== 1)
      $fatal(1, "a dynamic array's reverse and delete ran go() %0d %0d times",
             on_dynamic_reverse, on_dynamic_delete);
    if (dynamic_seen.size() !== 3 || dynamic_seen[0] !== 6 ||
        dynamic_seen[1] !== 5 || dynamic_seen[2] !== 4)
      $fatal(1, "owner.d reversed was %p, expected '{6, 5, 4}", dynamic_seen);
    if (owner.d.size() !== 0)
      $fatal(1, "owner.d was %p after delete, expected empty", owner.d);
    if (on_fixed_sort !== 1)
      $fatal(1, "a fixed-size array's sort ran go() %0d times", on_fixed_sort);
    if (fixed_seen[0] !== 7 || fixed_seen[1] !== 8 || fixed_seen[2] !== 9)
      $fatal(1, "owner.f sorted was %p, expected '{7, 8, 9}", fixed_seen);
    if (on_associative_delete !== 1)
      $fatal(1, "an associative array's delete ran go() %0d times",
             on_associative_delete);
    if (associative_count !== 1 || !associative_kept)
      $fatal(1, "owner.a held %0d entries, expected the one at 7", associative_count);
    if (on_string !== 2)
      $fatal(1, "putc and itoa ran go() %0d times, expected 2", on_string);
    if (string_seen != "zbc")
      $fatal(1, "owner.s after putc was %s, expected zbc", string_seen);
    if (owner.s != "42")
      $fatal(1, "owner.s after itoa was %s, expected 42", owner.s);

    $display("All checks passed");
  end
endmodule
