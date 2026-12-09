// An ordering method reorders "the elements" of an unpacked array (LRM
// 7.12.2) and outdates no reference to one (LRM 13.5.2), and the standard does
// not say whether a reference bound to an element before the call goes on
// naming the position it was bound to or the element, wherever the order moved
// it. Lyra's choice: a fixed-size or dynamic array, which removes no single
// element, keeps its positions and the order moves the values among them, so
// the reference reads what the order put at its position and a write through
// it lands there; a queue keeps each element's identity, as its methods do
// (LRM 7.10.3), so the reference goes on reading the element it was bound to
// and a write through it lands where that element now is. Each position takes
// its new value as an assignment of that element, so a reference into an
// element that is itself a dynamic array is outdated, as LRM 13.5.2 says of
// an assignment: it reads what it read before, and what is written through it
// is not seen in the array. A shuffle is held to the same choice, whatever
// order it draws.
module Top;
  int fixed_array [3];
  int dynamic_array [];
  int queue [$];
  int nested [][];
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

  // Two methods on one binding: the reference stays at its position through
  // both.
  task automatic sort_then_reverse(ref int element);
    dynamic_array.sort();
    dynamic_array.reverse();
    seen = element;
    element = 80;
  endtask

  task automatic sort_by_size(ref int inner_element);
    nested.sort() with (item.size());
    seen = inner_element;
    inner_element = 70;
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

  // Whether `got` holds the 99 written through the reference at the position
  // `at` and, at the others, the elements of '{3, 1, 2} but `gone`, the one
  // the write replaced.
  function automatic bit shuffled_holds(int got [$], int at, int gone);
    int rest [$];
    if (got.size() != 3 || got[at] !== 99) return 0;
    foreach (got[i]) if (i != at) rest.push_back(got[i]);
    rest.push_back(gone);
    rest.sort();
    return rest[0] === 1 && rest[1] === 2 && rest[2] === 3;
  endfunction

  // Whether `got` holds what `method` leaves, with what was written through
  // the reference at the position `at`.
  function automatic bit holds(int got [$], int method, int at);
    if (got.size() != 3) return 0;
    for (int i = 0; i < 3; i++)
      if (got[i] !== (i == at ? 90 + method : ordered[method][i])) return 0;
    return 1;
  endfunction

  initial begin
    for (int m = 0; m < 5; m++) begin
      fixed_array = '{3, 1, 2};
      order_fixed(fixed_array[0], m);
      if (seen !== ordered[m][0] || !holds(fixed_array, m, 0))
        $fatal(1, "a fixed-size array's %s: the reference read %0d, the array held %p",
               names[m], seen, fixed_array);

      dynamic_array = '{3, 1, 2};
      order_dynamic(dynamic_array[0], m);
      if (seen !== ordered[m][0] || !holds(dynamic_array, m, 0))
        $fatal(1, "a dynamic array's %s: the reference read %0d, the array held %p",
               names[m], seen, dynamic_array);

      queue = '{3, 1, 2};
      order_queue(queue[0], m);
      if (seen !== 3 || !holds(queue, m, moved_to[m]))
        $fatal(1, "a queue's %s: the reference read %0d, the queue held %p", names[m], seen,
               queue);
    end

    dynamic_array = '{2, 3, 1};
    sort_then_reverse(dynamic_array[0]);
    if (seen !== 3 || dynamic_array[0] !== 80 || dynamic_array[1] !== 2 ||
        dynamic_array[2] !== 1)
      $fatal(1, "a dynamic array sorted then reversed: the reference read %0d, the array held %p",
             seen, dynamic_array);

    nested = new[2];
    nested[0] = '{5, 6, 7};
    nested[1] = '{1};
    sort_by_size(nested[0][0]);
    if (seen !== 5 || nested.size() !== 2 || nested[0].size() !== 1 || nested[0][0] !== 1 ||
        nested[1].size() !== 3 || nested[1][0] !== 5 || nested[1][1] !== 6 || nested[1][2] !== 7)
      $fatal(1, "a dynamic array of dynamic arrays sorted: the reference read %0d, the array held %p",
             seen, nested);

    texts = '{"the third string, long enough to own its storage",
              "the first string, long enough to own its storage",
              "the second string, long enough to own its storage"};
    order_texts(texts[0]);
    if (seen_text != "the first string, long enough to own its storage" ||
        texts[0] != "written" || texts[1] != "the second string, long enough to own its storage" ||
        texts[2] != "the third string, long enough to own its storage")
      $fatal(1, "a dynamic array of strings sorted: the reference read '%s', the array held %p",
             seen_text, texts);

    fixed_array = '{3, 1, 2};
    shuffle_fixed(fixed_array[0]);
    if (!shuffled_holds(fixed_array, 0, seen))
      $fatal(1, "a fixed-size array's shuffle: the reference read %0d, the array held %p",
             seen, fixed_array);

    dynamic_array = '{3, 1, 2};
    shuffle_dynamic(dynamic_array[0]);
    if (!shuffled_holds(dynamic_array, 0, seen))
      $fatal(1, "a dynamic array's shuffle: the reference read %0d, the array held %p",
             seen, dynamic_array);

    queue = '{3, 1, 2};
    shuffle_queue(queue[0]);
    begin
      int written_at [$];
      written_at = queue.find_first_index(x) with (x == 99);
      if (seen !== 3 || written_at.size() != 1 || !shuffled_holds(queue, written_at[0], 3))
        $fatal(1, "a queue's shuffle: the reference read %0d, the queue held %p", seen,
               queue);
    end

    $display("All checks passed");
  end
endmodule
