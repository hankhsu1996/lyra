// A queue's bound is stated where the queue is declared (LRM 7.10), and it holds
// after every later write (LRM 7.10.5): assigning a queue of another bound gives
// the target its elements and leaves the target's own bound as it is, whether
// the target is a variable, a static, a class property, a member of a structure
// or an element of an array, and whether it was declared with an initializer or
// without one. An element is one of its array, so an array of bounded queues
// holds each element to that bound however the element came to be: by a push, by
// `new[]` (LRM 7.5.1), by naming an absent index of an associative array (LRM
// 7.8.7), or by a whole assignment. A value taken out of such an array --
// popped, sliced, copied by a loop, answered by a locator -- is written to a
// variable of its own bound. Each check grows the queue after the assignment,
// since a queue that took the bound of its source shows only then.
module Top;
  typedef int bounded_q [$:1];
  typedef int free_q [$];

  typedef struct {
    int id;
    bounded_q held;
  } holder_t;

  class Owner;
    bounded_q plain;
    bounded_q set = '{1};
    static bounded_q shared = '{1};
    int unlimited [$] = plain;
  endclass

  // A constructor may reach a derived class's property before the derived class
  // gives it its value (LRM 8.7), and the property is bounded by then.
  class Reaching;
    function new();
      fill();
    endfunction
    virtual function void fill();
    endfunction
  endclass

  class Reached extends Reaching;
    static int seen;
    bounded_q early;
    virtual function void fill();
      early = '{1, 2, 3};
      early.push_back(9);
      seen = early.size();
    endfunction
  endclass

  function automatic void grow(string what, free_q value);
    if (value.size() !== 2 || value[0] !== 1 || value[1] !== 2)
      $fatal(1, "%s held %p, expected 1 and 2", what, value);
  endfunction

  function automatic int counted();
    static bounded_q kept = '{5};
    kept.push_back(6);
    kept.push_back(7);
    return kept.size();
  endfunction

  bounded_q source = '{1, 2};
  free_q three = '{1, 2, 3};
  bounded_q plain;

  holder_t holder;
  holder_t holders [$];
  Owner owner;
  Reached reached;

  bounded_q fixed [2];
  bounded_q dynamic_rows [];
  bounded_q keyed [string];
  bounded_q rows [$:2];
  free_q free_rows [$];
  free_q taken;
  free_q located [$];
  bounded_q deep [2][$];

  initial begin
    // A variable, declared from a value of another bound.
    automatic bounded_q from_wider = three;
    automatic free_q from_narrower = source;
    automatic int middle [$:2] = source;
    from_wider.push_back(9);
    grow("a queue initialized from a longer one", from_wider);
    from_narrower.push_back(3);
    from_narrower.push_back(4);
    if (from_narrower.size() !== 4)
      $fatal(1, "an unbounded queue initialized from a bounded one held %p", from_narrower);
    middle.push_back(3);
    middle.push_back(4);
    if (middle.size() !== 3 || middle[2] !== 3)
      $fatal(1, "a queue initialized from one of a tighter bound held %p", middle);

    // A variable, assigned from one.
    plain = three;
    plain.push_back(9);
    grow("a queue assigned a longer one", plain);
    three = plain;
    three.push_back(3);
    if (three.size() !== 3 || three[2] !== 3)
      $fatal(1, "an unbounded queue assigned a bounded one held %p", three);

    // A variable declared again each time its block is entered.
    repeat (2) begin
      automatic bounded_q again;
      automatic bounded_q begun = '{1};
      if (again.size() !== 0) $fatal(1, "a queue declared again held %p", again);
      again = three;
      again.push_back(9);
      grow("a queue declared in a loop", again);
      begun.push_back(2);
      begun.push_back(9);
      grow("a queue declared in a loop with a value", begun);
    end
    if (counted() !== 2 || counted() !== 2)
      $fatal(1, "a static queue of a function held more than its bound");

    // A class's properties.
    owner = new;
    owner.plain = three;
    owner.plain.push_back(9);
    grow("a property", owner.plain);
    owner.set.push_back(2);
    owner.set.push_back(9);
    grow("a property given a value", owner.set);
    Owner::shared.push_back(2);
    Owner::shared.push_back(9);
    grow("a static property", Owner::shared);
    owner.unlimited = '{1, 2, 3};
    if (owner.unlimited.size() !== 3)
      $fatal(1, "an unbounded property given a bounded queue held %p", owner.unlimited);

    reached = new;
    if (Reached::seen !== 2)
      $fatal(1, "a property its base's constructor reached held %0d", Reached::seen);
    reached.early = three;
    reached.early.push_back(9);
    grow("a property its base's constructor reached", reached.early);

    // A structure's member, its own and one held by a queue.
    holder.held = three;
    holder.held.push_back(9);
    grow("a structure's member", holder.held);
    holders.push_back(holder);
    holders[0].held.push_back(9);
    grow("the member of a structure in a queue", holders[0].held);
    holders.push_back('{3, three});
    holders[$].held.push_back(9);
    grow("the member of a structure a pattern gave", holders[$].held);

    // An element of each kind of array.
    foreach (fixed[i]) begin
      fixed[i] = three;
      fixed[i].push_back(9);
      grow("an element of a fixed-size array", fixed[i]);
    end
    dynamic_rows = new[2];
    dynamic_rows[1] = three;
    dynamic_rows[1].push_back(9);
    grow("an element of a new dynamic array", dynamic_rows[1]);
    dynamic_rows = new[3](dynamic_rows);
    dynamic_rows[1].push_back(9);
    dynamic_rows[2] = three;
    dynamic_rows[2].push_back(9);
    grow("an element kept by a longer dynamic array", dynamic_rows[1]);
    grow("an element added by a longer dynamic array", dynamic_rows[2]);
    keyed["a"] = three;
    keyed["a"].push_back(9);
    grow("an entry of an associative array", keyed["a"]);
    keyed["b"].push_back(1);
    keyed["b"].push_back(2);
    keyed["b"].push_back(9);
    grow("an entry a push made", keyed["b"]);

    rows.push_back(three);
    rows.push_front(three);
    rows.insert(1, three);
    foreach (rows[i]) begin
      rows[i].push_back(9);
      grow("an element pushed into a queue", rows[i]);
    end
    rows.push_back(three);
    if (rows.size() !== 3) $fatal(1, "a queue of queues held %0d", rows.size());
    rows.delete(2);
    rows[2] = three;
    rows[2].push_back(9);
    grow("an element written past the last one", rows[2]);
    deep[1].push_back(three);
    deep[1][0].push_back(9);
    grow("an element two arrays deep", deep[1][0]);

    // A value taken out of an array of bounded queues.
    taken = rows.pop_front();
    taken.push_back(3);
    if (taken.size() !== 3) $fatal(1, "a popped element held %p", taken);
    taken = rows.pop_back();
    taken.push_back(3);
    if (taken.size() !== 3) $fatal(1, "an element popped off the back held %p", taken);
    rows.push_back(three);
    free_rows = rows[0:1];
    free_rows[1].push_back(3);
    if (free_rows[1].size() !== 3) $fatal(1, "a slice's element held %p", free_rows[1]);
    free_rows = {rows, rows};
    free_rows[3].push_back(3);
    if (free_rows[3].size() !== 3)
      $fatal(1, "a concatenation's element held %p", free_rows[3]);
    located = rows.find with (item.size() == 2);
    located[0].push_back(3);
    if (located[0].size() !== 3) $fatal(1, "a located element held %p", located[0]);
    rows = free_rows;
    foreach (rows[i]) begin
      rows[i].push_back(9);
      grow("an element assigned with its queue", rows[i]);
    end
    $display("All checks passed");
  end
endmodule
