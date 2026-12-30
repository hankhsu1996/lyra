// A class an interface declares is a type of its own in each instance of the
// interface (LRM 6.22), which a module names through a port (LRM 6.18), so a
// package's generic class applied to it is one specialization per instance,
// each with its own static properties (LRM 8.25). What the generic class does
// with its parameter it does with that instance's class: it constructs objects
// of it with the constructor's own defaults (LRM 8.7), calls its static
// functions and tasks and its virtual methods, reads and writes its static
// properties (LRM 8.9), accepts by a cast only objects of it (LRM 8.16), and
// extends it (LRM 8.13). A class of the package as the argument gives a
// specialization belonging to no instance, which the same generic class serves.
package lib;
  virtual class Item;
    pure virtual function int weight();
  endclass

  class Plain extends Item;
    static int made = 0;
    static int last = -1;
    int size;

    function new(int size = 3);
      this.size = size;
      made = made + 1;
    endfunction

    virtual function int weight();
      return size;
    endfunction

    static function int base();
      return 0;
    endfunction

    static function int total(int scale);
      return made * scale;
    endfunction

    static task note(input int value, output int previous);
      previous = last;
      #1 last = value;
    endtask
  endclass

  class Holder #(type T = Plain);
    static int uses = 0;
    static int starting = T::base() + 7;
    T held;

    function new();
      held = new;
      uses = uses + 1;
    endfunction

    function void replace(int size);
      held = new(size);
      T::made = T::made + 100;
    endfunction

    function int weight();
      return held.weight();
    endfunction

    static function int total(int scale);
      return T::total(scale);
    endfunction

    static task note(input int value, output int previous);
      T::note(value, previous);
    endtask

    static function bit accepts(Item item);
      T as_held;
      return $cast(as_held, item);
    endfunction

    class Count;
      static int beside = T::base() + 40;
    endclass
  endclass

  // A generic class naming another specialization on its own argument.
  class Outer #(type T = Plain);
    Holder #(T) inner;

    function new();
      inner = new;
    endfunction

    static function int uses();
      return Holder #(T)::uses;
    endfunction
  endclass

  // A generic class extending its argument.
  class Heavier #(type T = Plain) extends T;
    function new();
      super.new(20);
    endfunction

    virtual function int weight();
      return super.weight() + 1000;
    endfunction
  endclass

  class Pair #(type A = Plain, type B = Plain);
    static function int apart();
      return A::made * 1000 + B::made;
    endfunction
  endclass
endpackage

interface Port #(int Base = 0);
  import lib::*;

  class Local extends Item;
    static int made = 0;
    static int last = Base;
    int size;

    function new(int size = Base + 1);
      this.size = size;
      made = made + 1;
    endfunction

    virtual function int weight();
      return size * 2 + Base;
    endfunction

    static function int base();
      return Base;
    endfunction

    static function int total(int scale);
      return made * scale + Base;
    endfunction

    static task note(input int value, output int previous);
      previous = last;
      #1 last = value + Base;
    endtask
  endclass
endinterface

module User (Port p, Port other);
  import lib::*;

  typedef p.Local own_t;
  typedef other.Local other_t;
  typedef Holder #(own_t) holder_t;

  holder_t holder;
  Outer #(own_t) outer;
  Heavier #(own_t) heavier;

  function automatic void make();
    holder = new;
    outer = new;
    heavier = new;
  endfunction

  function automatic int starting();
    return holder_t::starting;
  endfunction

  function automatic int beside();
    return holder_t::Count::beside;
  endfunction

  function automatic int uses();
    return holder_t::uses;
  endfunction

  function automatic int outer_uses();
    return Outer #(own_t)::uses();
  endfunction

  function automatic int made();
    return own_t::made;
  endfunction

  function automatic int last();
    return own_t::last;
  endfunction

  function automatic int total(int scale);
    return holder_t::total(scale);
  endfunction

  function automatic bit accepts(Item item);
    return holder_t::accepts(item);
  endfunction

  function automatic int apart();
    return Pair #(own_t, other_t)::apart();
  endfunction

  task automatic note(input int value, output int previous);
    holder_t::note(value, previous);
  endtask
endmodule

module Top;
  import lib::*;

  Port #(.Base(10)) pa ();
  Port #(.Base(50)) pb ();
  User one (.p(pa), .other(pb));
  User two (.p(pb), .other(pa));
  Holder #(Plain) plain;
  int previous;

  initial begin
    // Static initializers reach the argument's class before anything runs.
    if (Holder #(Plain)::starting !== 7)
      $fatal(1, "starting was %0d, expected 7", Holder #(Plain)::starting);
    if (one.starting() !== 17)
      $fatal(1, "starting was %0d, expected 17", one.starting());
    if (two.starting() !== 57)
      $fatal(1, "starting was %0d, expected 57", two.starting());

    plain = new;
    one.make();
    two.make();
    two.make();
    if (one.beside() !== 50 || two.beside() !== 90)
      $fatal(1, "a class declared inside is initialized before any procedure");

    // Each constructor's own default, and each class's own virtual method.
    if (plain.weight() !== 3)
      $fatal(1, "weight was %0d, expected 3", plain.weight());
    if (one.holder.weight() !== 32)
      $fatal(1, "weight was %0d, expected 32", one.holder.weight());
    if (two.holder.weight() !== 152)
      $fatal(1, "weight was %0d, expected 152", two.holder.weight());

    // Each make constructs a holder, one inside an outer, and a heavier, so
    // it uses the holder's type twice and makes three of the argument.
    if (Holder #(Plain)::uses !== 1 || one.uses() !== 2 || two.uses() !== 4)
      $fatal(1, "each instance's specialization counts its own");
    if (one.outer_uses() !== 2 || two.outer_uses() !== 4)
      $fatal(1, "a specialization named inside another is of the same type");
    if (Plain::made !== 1 || one.made() !== 3 || two.made() !== 6)
      $fatal(1, "each argument counts its own");
    one.holder.replace(6);
    if (one.holder.weight() !== 22)
      $fatal(1, "weight was %0d, expected 22", one.holder.weight());
    if (Plain::made !== 1 || one.made() !== 104 || two.made() !== 6)
      $fatal(1, "a write through the argument reaches its own class alone");
    if (Holder #(Plain)::total(2) !== 2)
      $fatal(1, "total was %0d, expected 2", Holder #(Plain)::total(2));
    if (one.total(2) !== 218)
      $fatal(1, "total was %0d, expected 218", one.total(2));
    if (two.total(2) !== 62)
      $fatal(1, "total was %0d, expected 62", two.total(2));

    // The same two classes as the arguments in either order.
    if (one.apart() !== 104006)
      $fatal(1, "apart was %0d, expected 104006", one.apart());
    if (two.apart() !== 6104)
      $fatal(1, "apart was %0d, expected 6104", two.apart());

    // A task of the argument.
    two.note(4, previous);
    if (previous !== 50 || two.last() !== 54 || one.last() !== 10)
      $fatal(1, "a task called through the argument runs as its class");
    Holder #(Plain)::note(4, previous);
    if (previous !== -1 || Plain::last !== 4)
      $fatal(1, "a task of the package's class runs as that class");

    // A class extending its argument.
    if (one.heavier.weight() !== 1050)
      $fatal(1, "weight was %0d, expected 1050", one.heavier.weight());
    if (two.heavier.weight() !== 1090)
      $fatal(1, "weight was %0d, expected 1090", two.heavier.weight());

    // A cast.
    if (!one.accepts(one.holder.held) || !one.accepts(one.heavier))
      $fatal(1, "objects of the argument and of a class extending it");
    if (one.accepts(two.holder.held) || one.accepts(two.heavier))
      $fatal(1, "objects of another instance's class are not of this one's");
    if (one.accepts(plain.held) || Holder #(Plain)::accepts(one.holder.held))
      $fatal(1, "nor is the package's class either's");
    $display("All checks passed");
  end
endmodule
