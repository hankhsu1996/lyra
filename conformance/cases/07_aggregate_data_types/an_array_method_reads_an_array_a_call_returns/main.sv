// An array method that only reads its array is called on whatever an
// expression yields (LRM 7.12, Syntax 7-5), so the array it reads may be a
// value a function returns rather than a variable. Each locator, reduction and mapping method (LRM 7.12.1,
// 7.12.3, 7.12.5), with and without a `with` clause, reads such a value of
// every kind of unpacked array, evaluates the function once, and answers what
// it answers for a variable holding the same value. A fixed-size array's index
// is the one its declaration gives it (LRM 7.12.4), and a clause reads the
// variables around the call as any expression does. The same holds of a
// bounded queue, an associative array whose index is a string, an array with no
// entries -- whose reduction answers its type's default and whose locators
// answer no element -- a call in a static variable's initializer, and an array
// that is a member of a tagged union.
module Top;
  typedef int queue_t[$];
  typedef int dynamic_t[];
  typedef int fixed_t[3];
  typedef int ranged_t[5:7];
  typedef int associative_t[int];
  typedef int bounded_t[$:3];
  typedef int named_t[string];
  typedef union tagged {
    int whole;
    fixed_t parts;
  } holder_t;

  int calls;
  int scale;

  function automatic queue_t gq();
    calls = calls + 1;
    return '{3, 1, 2, 3};
  endfunction

  function automatic dynamic_t gd();
    calls = calls + 1;
    return '{4, 6, 5};
  endfunction

  function automatic fixed_t gf();
    calls = calls + 1;
    return '{7, 9, 8};
  endfunction

  function automatic ranged_t gr();
    calls = calls + 1;
    return '{1, 2, 1};
  endfunction

  function automatic bounded_t gb();
    calls = calls + 1;
    return '{9, 4, 9};
  endfunction

  function automatic named_t gn();
    named_t r;
    calls = calls + 1;
    r["b"] = 2;
    r["a"] = 1;
    r["c"] = 2;
    return r;
  endfunction

  function automatic queue_t ge();
    calls = calls + 1;
    return {};
  endfunction

  function automatic associative_t ga();
    associative_t r;
    calls = calls + 1;
    r[10] = 2;
    r[20] = 5;
    r[30] = 2;
    return r;
  endfunction

  int q_sum, q_sum_with, q_product, q_and, q_or, q_xor;
  int d_sum, d_sum_with, f_sum, f_sum_with, a_sum, a_sum_with;
  queue_t q_find, q_find_first, q_find_last;
  queue_t q_find_index, q_find_first_index, q_find_last_index;
  queue_t q_min, q_max, q_min_with, q_max_with;
  queue_t q_unique, q_unique_with, q_unique_index;
  queue_t d_find, f_find, a_find, r_find_index, f_find_index;
  int a_find_index[$];
  queue_t q_map;
  dynamic_t d_map;
  fixed_t f_map;
  int r_index_sum;
  int on_q, on_d, on_f, on_r, on_a, on_b, on_n, on_e;
  int b_sum;
  queue_t b_unique_index;
  string n_find_index[$];
  int n_sum_with;
  int e_sum;
  queue_t e_min, e_find, e_last;
  int initialized = gq().sum() with (item * 2);
  holder_t holder = tagged parts '{2, 3, 4};
  int member_product;

  initial begin
    scale = 10;

    calls = 0;
    q_sum = gq().sum();
    q_sum_with = gq().sum() with (item * scale);
    q_product = gq().product();
    q_and = gq().and();
    q_or = gq().or();
    q_xor = gq().xor();
    q_find = gq().find(x) with (x > 1);
    q_find_first = gq().find_first with (item == 3);
    q_find_last = gq().find_last with (item < 3);
    q_find_index = gq().find_index with (item == 3);
    q_find_first_index = gq().find_first_index with (item == 3);
    q_find_last_index = gq().find_last_index with (item == 3);
    q_min = gq().min();
    q_max = gq().max();
    q_min_with = gq().min() with (-item);
    q_max_with = gq().max() with (-item);
    q_unique = gq().unique();
    q_unique_with = gq().unique() with (item % 2);
    q_unique_index = gq().unique_index();
    q_map = gq().map() with (item + item.index);
    on_q = calls;

    calls = 0;
    d_sum = gd().sum();
    d_sum_with = gd().sum() with (item.index);
    d_find = gd().find with (item > 4);
    d_map = gd().map() with (item * 2);
    on_d = calls;

    calls = 0;
    f_sum = gf().sum();
    f_sum_with = gf().sum() with (item - scale);
    f_find = gf().find with (item != 9);
    f_find_index = gf().find_index with (item > 7);
    f_map = gf().map() with (item.index);
    on_f = calls;

    calls = 0;
    r_find_index = gr().find_index with (item == 1);
    r_index_sum = gr().sum() with (item.index);
    on_r = calls;

    calls = 0;
    b_sum = gb().sum();
    b_unique_index = gb().unique_index() with (item % 2);
    on_b = calls;

    calls = 0;
    n_find_index = gn().find_index with (item == 2);
    n_sum_with = gn().sum() with (item.index == "a" ? 10 : item);
    on_n = calls;

    calls = 0;
    e_sum = ge().sum() with (item + 1);
    e_min = ge().min();
    e_find = ge().find with (item > 0);
    e_last = ge().find_last_index with (item > 0);
    on_e = calls;

    member_product = holder.parts.product();

    calls = 0;
    a_sum = ga().sum();
    a_sum_with = ga().sum() with (item.index);
    a_find = ga().find with (item == 2);
    a_find_index = ga().find_index with (item == 2);
    on_a = calls;
  end

  final begin
    if (on_q !== 20 || on_d !== 4 || on_f !== 5 || on_r !== 2 || on_a !== 4)
      $fatal(1, "the functions ran %0d %0d %0d %0d %0d times, expected 20 4 5 2 4",
             on_q, on_d, on_f, on_r, on_a);

    if (q_sum !== 9 || q_sum_with !== 90 || q_product !== 18)
      $fatal(1, "a queue's sum, sum with and product were %0d %0d %0d, expected 9 90 18",
             q_sum, q_sum_with, q_product);
    if (q_and !== 0 || q_or !== 3 || q_xor !== 3)
      $fatal(1, "a queue's and, or and xor were %0d %0d %0d, expected 0 3 3",
             q_and, q_or, q_xor);
    if (q_find != queue_t'{3, 2, 3} || q_find_first != queue_t'{3} || q_find_last != queue_t'{2})
      $fatal(1, "a queue's find, find_first and find_last were %p %p %p", q_find,
             q_find_first, q_find_last);
    if (q_find_index != queue_t'{0, 3} || q_find_first_index != queue_t'{0} ||
        q_find_last_index != queue_t'{3})
      $fatal(1, "a queue's index locators were %p %p %p", q_find_index,
             q_find_first_index, q_find_last_index);
    if (q_min != queue_t'{1} || q_max != queue_t'{3} || q_min_with != queue_t'{3} || q_max_with != queue_t'{1})
      $fatal(1, "a queue's min, max and their with forms were %p %p %p %p", q_min,
             q_max, q_min_with, q_max_with);
    if (q_unique.size() !== 3 || q_unique_with.size() !== 2 ||
        q_unique_index.size() !== 3)
      $fatal(1, "a queue's unique forms held %0d %0d %0d entries, expected 3 2 3",
             q_unique.size(), q_unique_with.size(), q_unique_index.size());
    if (q_map != queue_t'{3, 2, 4, 6})
      $fatal(1, "a queue's map was %p, expected '{3, 2, 4, 6}", q_map);

    if (d_sum !== 15 || d_sum_with !== 3 || d_find != queue_t'{6, 5} ||
        d_map != dynamic_t'{8, 12, 10})
      $fatal(1, "a dynamic array's methods were %0d %0d %p %p", d_sum, d_sum_with,
             d_find, d_map);

    if (f_sum !== 24 || f_sum_with !== -6 || f_find != queue_t'{7, 8} ||
        f_find_index != queue_t'{1, 2} || f_map != fixed_t'{0, 1, 2})
      $fatal(1, "a fixed-size array's methods were %0d %0d %p %p %p", f_sum,
             f_sum_with, f_find, f_find_index, f_map);

    if (r_find_index != queue_t'{5, 7} || r_index_sum !== 18)
      $fatal(1, "an array declared [5:7] answered %p and %0d, expected '{5, 7} and 18",
             r_find_index, r_index_sum);

    if (a_sum !== 9 || a_sum_with !== 60 || a_find != queue_t'{2, 2} ||
        a_find_index != queue_t'{10, 30})
      $fatal(1, "an associative array's methods were %0d %0d %p %p", a_sum,
             a_sum_with, a_find, a_find_index);

    if (on_b !== 2 || b_sum !== 22 || b_unique_index != queue_t'{0, 1})
      $fatal(1, "a bounded queue ran %0d times and answered %0d and %p", on_b,
             b_sum, b_unique_index);
    if (on_n !== 2 || n_find_index.size() !== 2 || n_find_index[0] != "b" ||
        n_find_index[1] != "c" || n_sum_with !== 14)
      $fatal(1, "a string-indexed array ran %0d times and answered %p and %0d", on_n,
             n_find_index, n_sum_with);
    if (on_e !== 4 || e_sum !== 0 || e_min.size() !== 0 || e_find.size() !== 0 ||
        e_last.size() !== 0)
      $fatal(1, "an empty queue ran %0d times and answered %0d, %p, %p and %p", on_e,
             e_sum, e_min, e_find, e_last);
    if (initialized !== 18)
      $fatal(1, "a static initializer's sum was %0d, expected 18", initialized);
    if (member_product !== 24)
      $fatal(1, "a tagged union member's product was %0d, expected 24",
             member_product);

    $display("All checks passed");
  end
endmodule
