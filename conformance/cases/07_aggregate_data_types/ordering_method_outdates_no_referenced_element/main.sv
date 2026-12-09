// An ordering method reorders the elements of an unpacked array (LRM 7.12.2),
// and none of them is among the operations that outdate a reference to an
// element of a dynamic array or a queue (LRM 13.5.2, 7.10.3); an element of a
// fixed-size array is never outdated. So a reference bound to an element
// before `reverse`, `shuffle`, or `sort` or `rsort` with or without a with
// clause, still names an element of the array after it: it reads that element,
// and what is written through it is seen in the array. Which element the
// standard does not say -- the one the order put at the position the reference
// was bound to, or the one it was bound to, wherever the order moved it -- so
// either passes here, for a fixed-size array, a dynamic array of integers and
// of strings, and a queue, and a shuffle passes whatever order it draws.
module Top;
  int fixed_array [3];
  int dynamic_array [];
  int queue [$];
  string texts [];
  int seen;
  string seen_text;

  // The methods in turn, what each leaves '{3, 1, 2} holding, and where each
  // moves the 3 that was at position 0.
  string names [5] = '{"sort", "rsort", "reverse", "sort with", "rsort with"};
  int ordered [5][3] = '{'{1, 2, 3}, '{3, 2, 1}, '{2, 1, 3}, '{3, 2, 1}, '{1, 2, 3}};
  int moved_to [5] = '{2, 0, 2, 0, 2};

  task automatic order_fixed(ref int element, input int method);
    case (method)
      0: fixed_array.sort();
      1: fixed_array.rsort();
      2: fixed_array.reverse();
      3: fixed_array.sort() with (-item);
      4: fixed_array.rsort() with (-item);
    endcase
    seen = element;
    element = 90 + method;
  endtask

  task automatic order_dynamic(ref int element, input int method);
    case (method)
      0: dynamic_array.sort();
      1: dynamic_array.rsort();
      2: dynamic_array.reverse();
      3: dynamic_array.sort() with (-item);
      4: dynamic_array.rsort() with (-item);
    endcase
    seen = element;
    element = 90 + method;
  endtask

  task automatic order_queue(ref int element, input int method);
    case (method)
      0: queue.sort();
      1: queue.rsort();
      2: queue.reverse();
      3: queue.sort() with (-item);
      4: queue.rsort() with (-item);
    endcase
    seen = element;
    element = 90 + method;
  endtask

  task automatic order_texts(ref string text);
    texts.sort();
    seen_text = text;
    text = "written";
  endtask

  task automatic shuffle_fixed(ref int element);
    fixed_array.shuffle();
    seen = element;
    element = 99;
  endtask

  task automatic shuffle_dynamic(ref int element);
    dynamic_array.shuffle();
    seen = element;
    element = 99;
  endtask

  task automatic shuffle_queue(ref int element);
    queue.shuffle();
    seen = element;
    element = 99;
  endtask

  // Whether the reference read one element of `got` and then wrote 99 over
  // it: `got` holds one 99 and, with what the reference read, the elements of
  // '{3, 1, 2}.
  function automatic bit shuffled_one_element(int got [$]);
    int rest [$];
    int written = 0;
    if (got.size() != 3) return 0;
    foreach (got[i]) begin
      if (got[i] === 99) written++;
      else rest.push_back(got[i]);
    end
    rest.push_back(seen);
    rest.sort();
    return written == 1 && rest[0] === 1 && rest[1] === 2 && rest[2] === 3;
  endfunction

  // Whether `got` holds what `method` leaves, with what was written through
  // the reference at the position `at`.
  function automatic bit holds(int got [$], int method, int at);
    if (got.size() != 3) return 0;
    for (int i = 0; i < 3; i++)
      if (got[i] !== (i == at ? 90 + method : ordered[method][i])) return 0;
    return 1;
  endfunction

  // Whether the reference read and then wrote one element of `got`: the one
  // at the position it was bound to, or the one it was bound to.
  function automatic bit one_element(int got [$], int method);
    return (seen === ordered[method][0] && holds(got, method, 0)) ||
           (seen === 3 && holds(got, method, moved_to[method]));
  endfunction

  initial begin
    for (int m = 0; m < 5; m++) begin
      fixed_array = '{3, 1, 2};
      order_fixed(fixed_array[0], m);
      if (!one_element(fixed_array, m))
        $fatal(1, "a fixed-size array's %s: the reference read %0d, the array held %p",
               names[m], seen, fixed_array);

      dynamic_array = '{3, 1, 2};
      order_dynamic(dynamic_array[0], m);
      if (!one_element(dynamic_array, m))
        $fatal(1, "a dynamic array's %s: the reference read %0d, the array held %p",
               names[m], seen, dynamic_array);

      queue = '{3, 1, 2};
      order_queue(queue[0], m);
      if (!one_element(queue, m))
        $fatal(1, "a queue's %s: the reference read %0d, the queue held %p", names[m], seen,
               queue);
    end

    texts = '{"the third string, long enough to own its storage",
              "the first string, long enough to own its storage",
              "the second string, long enough to own its storage"};
    order_texts(texts[0]);
    if (!(seen_text == "the first string, long enough to own its storage" &&
          texts[0] == "written" &&
          texts[1] == "the second string, long enough to own its storage" &&
          texts[2] == "the third string, long enough to own its storage") &&
        !(seen_text == "the third string, long enough to own its storage" &&
          texts[0] == "the first string, long enough to own its storage" &&
          texts[1] == "the second string, long enough to own its storage" &&
          texts[2] == "written"))
      $fatal(1, "a dynamic array of strings sorted: the reference read '%s', the array held %p",
             seen_text, texts);

    fixed_array = '{3, 1, 2};
    seen = 0;
    shuffle_fixed(fixed_array[0]);
    if (!shuffled_one_element(fixed_array))
      $fatal(1, "a fixed-size array's shuffle: the reference read %0d, the array held %p",
             seen, fixed_array);

    dynamic_array = '{3, 1, 2};
    seen = 0;
    shuffle_dynamic(dynamic_array[0]);
    if (!shuffled_one_element(dynamic_array))
      $fatal(1, "a dynamic array's shuffle: the reference read %0d, the array held %p",
             seen, dynamic_array);

    queue = '{3, 1, 2};
    seen = 0;
    shuffle_queue(queue[0]);
    if (!shuffled_one_element(queue))
      $fatal(1, "a queue's shuffle: the reference read %0d, the queue held %p", seen, queue);

    $display("All checks passed");
  end
endmodule
