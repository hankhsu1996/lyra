// An argument passed by reference is the variable the call names and no copy of
// it (LRM 13.5.2), and the two need only be of equivalent types, which queues of
// two bounds are (LRM 6.22.2). The bound belongs to that variable (LRM 7.10.5),
// so a write through the argument keeps what the variable admits, whatever bound
// the formal argument was declared with: a formal of no bound does not lift a
// variable's, and a formal of a bound puts none on a variable that has none.
// That holds for every write -- a push, an insertion, a write one past the last
// element, a whole assignment, a pattern -- and for whatever variable is passed:
// one of a module or a package, a class property, a member of a structure, an
// element of an array of each kind, and a queue of queues.
package Shared;
  int packaged [$:1];
endpackage

module Top;
  typedef int free_q [$];
  typedef int narrow_q [$:1];
  typedef int wide_q [$:3];

  typedef struct {
    int id;
    narrow_q held;
  } holder_t;

  class Owner;
    narrow_q plain;
    static narrow_q shared;
  endclass

  function automatic void push_free(ref free_q target);
    target = '{};
    for (int i = 1; i <= 5; i++) target.push_back(i);
  endfunction

  function automatic void push_narrow(ref narrow_q target);
    target = '{};
    for (int i = 1; i <= 5; i++) target.push_back(i);
  endfunction

  function automatic void push_wide(ref wide_q target);
    target = '{};
    for (int i = 1; i <= 5; i++) target.push_back(i);
  endfunction

  function automatic void front(ref free_q target);
    target = '{1, 2};
    target.push_front(0);
  endfunction

  function automatic void inserted(ref free_q target);
    target = '{1, 2};
    target.insert(1, 9);
  endfunction

  function automatic void past_the_end(ref free_q target);
    target = '{1, 2};
    target[$+1] = 9;
  endfunction

  function automatic void whole(ref free_q target, input free_q value);
    target = value;
  endfunction

  function automatic void joined(ref free_q target);
    target = '{1, 2};
    target = {target, 3, 4};
  endfunction

  function automatic void push_row(ref free_q target [$], input free_q row);
    target.push_back(row);
    target[0].push_back(9);
  endfunction

  function automatic void renew(ref free_q target []);
    target = new[2];
    push_free(target[1]);
  endfunction

  function automatic void enter(ref free_q target [string], input free_q row);
    target["k"] = row;
    target["n"].push_back(1);
    target["n"].push_back(2);
    target["n"].push_back(3);
  endfunction

  function automatic void fill(ref free_q target [2], input free_q row);
    target = '{row, row};
    target[1].push_back(9);
  endfunction

  function automatic void holds_two(string what, free_q value, int first, int second);
    if (value.size() !== 2 || value[0] !== first || value[1] !== second)
      $fatal(1, "%s left %p, expected %0d and %0d", what, value, first, second);
  endfunction

  free_q unlimited;
  narrow_q narrow;
  narrow_q other;
  wide_q wide;
  holder_t holder;
  Owner owner;
  narrow_q fixed [2];
  narrow_q dynamic_rows [];
  narrow_q keyed [string];
  narrow_q rows [$:1];
  free_q three = '{1, 2, 3};

  initial begin
    // Each pair of bounds.
    push_free(narrow);
    holds_two("a formal of no bound", narrow, 1, 2);
    push_wide(narrow);
    holds_two("a formal of a wider bound", narrow, 1, 2);
    push_narrow(narrow);
    holds_two("a formal of the same bound", narrow, 1, 2);
    push_narrow(unlimited);
    if (unlimited.size() !== 5)
      $fatal(1, "a bounded formal left %p in an unbounded queue", unlimited);
    push_narrow(wide);
    if (wide.size() !== 4 || wide[3] !== 4)
      $fatal(1, "a tighter formal left %p in a queue of four", wide);

    // Each kind of write.
    front(narrow);
    holds_two("push_front", narrow, 0, 1);
    inserted(narrow);
    holds_two("insert", narrow, 1, 9);
    past_the_end(narrow);
    holds_two("a write past the last element", narrow, 1, 2);
    narrow = '{};
    whole(narrow, three);
    holds_two("a whole assignment", narrow, 1, 2);
    joined(narrow);
    holds_two("a concatenation", narrow, 1, 2);
    front(unlimited);
    if (unlimited.size() !== 3) $fatal(1, "push_front left %p", unlimited);

    // Each kind of variable.
    push_free(Shared::packaged);
    holds_two("a package's queue", Shared::packaged, 1, 2);
    owner = new;
    push_free(owner.plain);
    holds_two("a property", owner.plain, 1, 2);
    push_free(Owner::shared);
    holds_two("a static property", Owner::shared, 1, 2);
    push_free(holder.held);
    holds_two("a structure's member", holder.held, 1, 2);
    push_free(fixed[1]);
    holds_two("an element of a fixed-size array", fixed[1], 1, 2);
    dynamic_rows = new[2];
    push_free(dynamic_rows[1]);
    holds_two("an element of a dynamic array", dynamic_rows[1], 1, 2);
    keyed["a"] = '{};
    push_free(keyed["a"]);
    holds_two("an entry of an associative array", keyed["a"], 1, 2);
    rows.push_back('{});
    push_free(rows[0]);
    holds_two("an element of a queue", rows[0], 1, 2);

    // An array of queues, whose elements are bounded and whose formal's are not.
    rows = '{};
    push_row(rows, three);
    push_row(rows, three);
    push_row(rows, three);
    if (rows.size() !== 2) $fatal(1, "a queue of queues held %0d", rows.size());
    holds_two("a row pushed", rows[1], 1, 2);
    holds_two("a row grown", rows[0], 1, 2);
    renew(dynamic_rows);
    holds_two("a row of a new array", dynamic_rows[1], 1, 2);
    enter(keyed, three);
    holds_two("an entry assigned", keyed["k"], 1, 2);
    holds_two("an entry a push made", keyed["n"], 1, 2);
    fill(fixed, three);
    holds_two("a row of an array assigned whole", fixed[0], 1, 2);
    holds_two("a row grown after it", fixed[1], 1, 2);

    // Nothing the calls did changed a bound.
    other = three;
    other.push_back(9);
    holds_two("another queue", other, 1, 2);
    $display("All checks passed");
  end
endmodule
