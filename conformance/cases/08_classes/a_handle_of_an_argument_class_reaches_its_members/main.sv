// Inside a generic class a type parameter is the class it was given (LRM 8.25),
// so a handle of it reaches what that class declares and what it inherits. A
// call of a virtual method runs the object's own override, whichever class of
// the lineage declares one (LRM 8.20), and an override may give back a class
// extending the one the first declaration gives back. A formal left out takes
// its default (LRM 13.5.3), a property is the object's own wherever the lineage
// declares it (LRM 8.4, 8.13), may be passed by reference (LRM 13.5.2) and
// chosen by `randomize` (LRM 18.6), and an event of the object wakes who waits
// on it (LRM 9.4.2).
package lib;
  interface class Labelled;
    pure virtual function string label();
  endclass

  virtual class Base implements Labelled;
    int hooks = 0;

    pure virtual function string kind();

    virtual function Base self();
      return this;
    endfunction

    virtual function int add(int x, int y = 1);
      return x + y;
    endfunction

    virtual function string label();
      return {"<", kind(), ">"};
    endfunction

    virtual task finish(input int after, output string by);
      #(after) by = {"base ", kind()};
    endtask

    function void post_randomize();
      hooks = hooks + 1;
    endfunction
  endclass

  class A extends Base;
    rand bit [7:0] value = 3;
    int items[$] = '{1, 2};
    event done;

    virtual function string kind();
      return "A";
    endfunction

    virtual function A self();
      return this;
    endfunction

    virtual function int add(int x, int y = 10);
      return x + y;
    endfunction

    function int twice();
      return 2 * int'(value);
    endfunction
  endclass

  // Its members stand elsewhere than those of `A` of the same names.
  class B extends Base;
    string note = "note";
    event done;
    int items[$] = '{7, 8, 9};
    rand bit [7:0] value = 4;

    virtual task finish(input int after, output string by);
      #(after) by = {"B ", note};
    endtask

    function int twice();
      return 20 * int'(value);
    endfunction

    virtual function int add(int x, int y = 20);
      return 2 * (x + y);
    endfunction

    virtual function B self();
      return this;
    endfunction

    virtual function string kind();
      return "B";
    endfunction
  endclass

  // Inherits every property it is asked for.
  class C extends A;
    typedef enum {X, Y} E;
    E e;

    virtual function string label();
      return "c";
    endfunction

    virtual function string kind();
      return {"C", super.kind()};
    endfunction

    virtual function C self();
      return this;
    endfunction
  endclass

  function automatic void bump(ref int x);
    x = x + 1;
  endfunction

  class User #(type T = A);
    T held;
    T all[$];

    function new();
      held = new;
      all.push_back(held);
    endfunction

    function string kinds(T x);
      return {x.kind(), held.kind(), all[0].label()};
    endfunction

    function string through_self(T x);
      T same;
      same = x.self();
      return same.self().kind();
    endfunction

    task finished(output string by);
      held.finish(2, by);
    endtask

    function int added();
      return held.add(1) + held.add(1, 2);
    endfunction

    function int read();
      return int'(held.value) + all[0].twice() + int'(held.self().value);
    endfunction

    function int write(int x);
      held.value = 8'(x);
      held.value[0] = 1;
      held.value += 2;
      bump(held.items[0]);
      held.items.push_back(x);
      return held.items.sum() + 1000 * int'(held.value);
    endfunction

    function int choose();
      T t;
      t = new;
      if (t.randomize() with { value > 40; value < 42; } != 1) return -1;
      if (std::randomize(t.value) with { t.value > 50; t.value < 52; } != 1)
        return -2;
      t.post_randomize();
      return 1000 * t.hooks + int'(t.value);
    endfunction

    function bit holds(Base b);
      return b == held;
    endfunction

    task woken(output bit by_event);
      by_event = 0;
      fork
        begin
          @(held.done);
          by_event = 1;
        end
        #1 -> held.done;
      join
    endtask
  endclass

  class Extending #(type T = A) extends T;
    function int mine();
      return int'(value) + this.twice() + items.size();
    endfunction
  endclass
endpackage

module Top;
  import lib::*;

  User #(A) of_a;
  User #(B) of_b;
  User #(C) of_c;
  Extending #(A) on_a;
  Extending #(B) on_b;
  string by_a = "unset", by_b = "unset", by_c = "unset";
  bit woken_a, woken_b, woken_c;

  function automatic void check(string what, string got, string expected);
    if (got != expected)
      $fatal(1, "%s was '%s', expected '%s'", what, got, expected);
  endfunction

  function automatic void check_int(string what, int got, int expected);
    if (got !== expected)
      $fatal(1, "%s was %0d, expected %0d", what, got, expected);
  endfunction

  initial begin
    of_a = new;
    of_b = new;
    of_c = new;
    on_a = new;
    on_b = new;

    check("A's kinds", of_a.kinds(of_a.held), "AA<A>");
    check("B's kinds", of_b.kinds(of_b.held), "BB<B>");
    check("C's kinds", of_c.kinds(of_c.held), "CACAc");
    check("the kinds a C has where an A is asked for", of_a.kinds(of_c.held), "CAA<A>");
    check("A through itself", of_a.through_self(of_a.held), "A");
    check("B through itself", of_b.through_self(of_b.held), "B");
    check("C through itself", of_c.through_self(of_c.held), "CA");

    check_int("A's sum", of_a.added(), 14);
    check_int("B's sum", of_b.added(), 48);
    check_int("C's sum", of_c.added(), 14);
    check_int("what A reads", of_a.read(), 12);
    check_int("what B reads", of_b.read(), 88);
    check_int("what C reads", of_c.read(), 12);
    check_int("what A wrote", of_a.write(10), 13014);
    check_int("what B wrote", of_b.write(20), 23045);
    check_int("what C wrote", of_c.write(30), 33034);
    check_int("what A chose", of_a.choose(), 2051);
    check_int("what B chose", of_b.choose(), 2051);
    check_int("what C chose", of_c.choose(), 2051);
    if (of_a.holds(of_a.held) !== 1 || of_a.holds(of_b.held) !== 0)
      $fatal(1, "a handle equals another naming its object and no other");

    of_a.finished(by_a);
    of_b.finished(by_b);
    of_c.finished(by_c);
    check("who finished A", by_a, "base A");
    check("who finished B", by_b, "B note");
    check("who finished C", by_c, "base CA");
    if ($time !== 6) $fatal(1, "finished at %0t, expected 6", $time);

    of_a.woken(woken_a);
    of_b.woken(woken_b);
    of_c.woken(woken_c);
    if ({woken_a, woken_b, woken_c} !== 3'b111)
      $fatal(1, "the events woke %b, expected 111", {woken_a, woken_b, woken_c});

    check_int("what a class extending A reads", on_a.mine(), 11);
    check_int("what a class extending B reads", on_b.mine(), 87);
    $display("All checks passed");
  end
endmodule
