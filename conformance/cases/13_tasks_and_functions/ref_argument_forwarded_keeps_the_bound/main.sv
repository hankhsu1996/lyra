// A reference passed on by reference is still the first call's variable (LRM
// 13.5.2), so a queue keeps the bound it was declared with (LRM 7.10.5) however
// many subroutines of whatever bounds stand between it and the write: a call
// that forwards its argument, a process a subroutine forks, a method, a virtual
// method called through its base class, a method of a class specialized by the
// queue's type, and a queue only read through a `const ref`.
module Top;
  typedef int free_q [$];
  typedef int narrow_q [$:1];
  typedef int wide_q [$:7];

  function automatic void push(ref free_q target, input int value);
    target.push_back(value);
  endfunction

  function automatic void through_wide(ref wide_q target, input int value);
    push(target, value);
  endfunction

  function automatic void through_narrow(ref narrow_q target, input int value);
    through_wide(target, value);
  endfunction

  function automatic int length(const ref wide_q target);
    return target.size();
  endfunction

  function automatic int length_through(const ref free_q target);
    return length(target);
  endfunction

  task automatic push_later(ref free_q target, input int value);
    fork
      #1 target.push_back(value);
      #2 target.push_back(value + 1);
      #3 target.push_back(value + 2);
    join
  endtask

  virtual class Base;
    pure virtual function void add(ref free_q target);
    function void add_twice(ref wide_q target);
      add(target);
      add(target);
    endfunction
  endclass

  class Front extends Base;
    virtual function void add(ref free_q target);
      target.push_front(8);
    endfunction
  endclass

  class Back extends Base;
    virtual function void add(ref free_q target);
      target.push_back(9);
    endfunction
  endclass

  class Filler #(type T = int);
    static function void fill(ref T target);
      for (int i = 1; i <= 4; i++) target.push_back(i);
    endfunction
  endclass

  function automatic void holds_two(string what, free_q value, int first, int second);
    if (value.size() !== 2 || value[0] !== first || value[1] !== second)
      $fatal(1, "%s left %p, expected %0d and %0d", what, value, first, second);
  endfunction

  narrow_q narrow;
  free_q unlimited;
  Front to_front;
  Back to_back;
  Base object;

  initial begin
    for (int i = 1; i <= 4; i++) through_narrow(narrow, i);
    holds_two("a forwarded reference", narrow, 1, 2);
    for (int i = 1; i <= 4; i++) through_narrow(unlimited, i);
    if (unlimited.size() !== 4)
      $fatal(1, "a reference forwarded through a bounded formal left %p", unlimited);
    if (length_through(narrow) !== 2 || length_through(unlimited) !== 4)
      $fatal(1, "a constant reference read the sizes %0d and %0d", length_through(narrow),
             length_through(unlimited));

    narrow = '{};
    push_later(narrow, 5);
    holds_two("a forked process", narrow, 5, 6);

    to_front = new;
    to_back = new;
    object = to_front;
    object.add_twice(narrow);
    holds_two("a virtual method", narrow, 8, 8);
    object = to_back;
    narrow = '{3};
    object.add_twice(narrow);
    holds_two("another override", narrow, 3, 9);

    narrow = '{};
    Filler#(free_q)::fill(narrow);
    holds_two("a class of an unbounded queue", narrow, 1, 2);
    unlimited = '{};
    Filler#(narrow_q)::fill(unlimited);
    if (unlimited.size() !== 4)
      $fatal(1, "a class of a bounded queue left %p", unlimited);
    $display("All checks passed");
  end
endmodule
