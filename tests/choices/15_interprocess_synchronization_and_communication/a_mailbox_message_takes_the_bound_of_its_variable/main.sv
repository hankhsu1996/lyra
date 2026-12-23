// The message a mailbox carries is named "any singular expression" (LRM
// 15.4.3 to 15.4.8), which a queue is not, and the standard says nothing of
// putting one. The front end accepts it, and Lyra carries it as it does any
// value, taken or copied into a variable of an equivalent type (LRM 15.4.5,
// 15.4.7), which a queue of another bound is (LRM 6.22.2). The variable's bound
// is its own (LRM 7.10.5), so it keeps the elements of the message its bound
// admits and is held to that bound after, while the message keeps all it was
// put with; and so does each queue of an array of them. This case holds Lyra to
// that.
module Top;
  typedef int free_q [$];
  typedef int narrow_q [$:1];
  typedef free_q free_pair [2];
  typedef narrow_q narrow_pair [2];

  function automatic void holds_two(string what, free_q value, int first, int second);
    if (value.size() !== 2 || value[0] !== first || value[1] !== second)
      $fatal(1, "%s held %p, expected %0d and %0d", what, value, first, second);
  endfunction

  mailbox #(free_q) free_box;
  mailbox #(narrow_q) narrow_box;
  free_q sent;
  narrow_q narrow;
  free_q unlimited;
  mailbox carrier;
  free_pair sent_pair = '{'{1, 2, 3}, '{4}};
  narrow_pair taken_pair;

  initial begin
    free_box = new;
    narrow_box = new;
    sent = '{1, 2, 3};
    free_box.put(sent);
    free_box.put(sent);

    free_box.peek(narrow);
    narrow.push_back(9);
    holds_two("a peeked message", narrow, 1, 2);
    narrow = '{};
    free_box.get(narrow);
    narrow.push_back(9);
    holds_two("a message taken", narrow, 1, 2);
    narrow = '{};
    if (free_box.try_peek(narrow) <= 0) $fatal(1, "try_peek found no message");
    holds_two("a message try_peek copied", narrow, 1, 2);
    if (free_box.try_get(unlimited) <= 0) $fatal(1, "try_get found no message");
    if (unlimited.size() !== 3) $fatal(1, "the message became %p", unlimited);

    narrow_box.put(sent);
    narrow_box.get(unlimited);
    holds_two("a message put as a bounded queue", unlimited, 1, 2);
    unlimited.push_back(3);
    if (unlimited.size() !== 3)
      $fatal(1, "a variable took the bound of its message: %p", unlimited);

    carrier = new;
    carrier.put(sent_pair);
    carrier.get(taken_pair);
    holds_two("an array's first queue", taken_pair[0], 1, 2);
    taken_pair[1].push_back(5);
    taken_pair[1].push_back(6);
    holds_two("an array's second queue grown", taken_pair[1], 4, 5);
    $display("All checks passed");
  end
endmodule
