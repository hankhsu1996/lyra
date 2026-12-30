// The standard orders no static initializer against another (LRM 10.5), so an
// instance's variable initializer reading a static property of a class the
// instance declares may see it initialized or still at its default, and so
// may a static initializer reading a package's variable (LRM 26.2), one
// reading a static property of the class its class extends, or one reading a
// static property of another class. Lyra initializes every package first, then
// the static properties of the classes the design's instances declare or are
// types of, then the instances' own variables; each package and each class
// after those whose variables and static properties its own initializers read;
// and each class that is a type of an instance also after the classes it
// extends and those whose static methods or constructors its initializers
// call. So every read here sees the value.
package settings_pkg;
  int base = 40;

  class Base #(type T = int);
    static int seed = 7;
  endclass

  class Other #(type T = int);
    static int seed = 9;
  endclass

  // Declared ahead of the class it reads (LRM 6.18), so an order following
  // the text would initialize it first.
  typedef class Late;

  class Reader #(type T = int);
    static int copy = Late #(T)::seed;
  endclass

  class Late #(type T = int);
    static int seed = 11;
  endclass

  class Derived #(type T = int) extends Base #(T);
    static int copy = Base #(T)::seed;
    static int read = Other #(T)::seed;
  endclass

  // Named by a method of the class it reads, which no initializer runs.
  typedef class Reading;

  class ReadBack #(type T = int);
    static int seed = 13;

    static function int other();
      return Reading #(T)::copy;
    endfunction
  endclass

  class Reading #(type T = int);
    static int copy = ReadBack #(T)::seed;
  endclass

  // Reading a class's static property from inside code of that class, which
  // the initializer of another enters: a static method, a constructor, and
  // both through a class that extends it and declares no static of its own.
  typedef class Seeded;
  typedef class Extending;

  class Entering #(type T = int);
    static int called = Seeded #(T)::get();
    static Seeded #(T) made = new;
    static Extending #(T) extended = new;
  endclass

  class Extending #(type T = int) extends Seeded #(T);
  endclass

  class Seeded #(type T = int);
    static int seed = 17;
    int got;

    static function int get();
      return seed;
    endfunction

    function new();
      got = seed;
    endfunction
  endclass

  // The same through a method the class inherits.
  class Inheriting #(type T = int) extends Seeded #(T);
    static int inherited = get();
  endclass

  function int one_more(int value);
    return value + 1;
  endfunction

  class Valued #(int V = 0);
    static int start = one_more(V);
  endclass

  // Two specializations running the same code, each read for its own value.
  int first = Valued #(5)::start;
  int second = Valued #(60)::start;
endpackage

interface Port;
  typedef enum { A, B } e;
endinterface

module Holder (Port p);
  class Counter;
    static int start = settings_pkg::base + 2;
  endclass

  // Declared ahead of the class it reads, as above.
  typedef class LateHere;

  class ReaderHere;
    static int copy = LateHere::seed;
  endclass

  class LateHere;
    static int seed = 15;
  endclass

  int read_at_declaration = Counter::start;
  int copied = settings_pkg::Derived #(p.e)::copy;
  int read = settings_pkg::Derived #(p.e)::read;
  int read_later = settings_pkg::Reader #(p.e)::copy;
  int read_back = settings_pkg::ReadBack #(p.e)::other();
  int read_here = ReaderHere::copy;
  int called = settings_pkg::Entering #(p.e)::called;
  int made = settings_pkg::Entering #(p.e)::made.got;
  int extended = settings_pkg::Entering #(p.e)::extended.got;
  int inherited = settings_pkg::Inheriting #(p.e)::inherited;
endmodule

module Top;
  Port port ();
  Holder holder (port);

  final begin
    if (holder.read_at_declaration !== 42)
      $fatal(1, "read_at_declaration was %0d, expected 42",
             holder.read_at_declaration);
    if (holder.copied !== 7)
      $fatal(1, "copied was %0d, expected 7", holder.copied);
    if (holder.read !== 9)
      $fatal(1, "read was %0d, expected 9", holder.read);
    if (holder.read_later !== 11)
      $fatal(1, "read_later was %0d, expected 11", holder.read_later);
    if (holder.read_back !== 13)
      $fatal(1, "read_back was %0d, expected 13", holder.read_back);
    if (holder.read_here !== 15)
      $fatal(1, "read_here was %0d, expected 15", holder.read_here);
    if (holder.called !== 17)
      $fatal(1, "called was %0d, expected 17", holder.called);
    if (holder.made !== 17)
      $fatal(1, "made was %0d, expected 17", holder.made);
    if (holder.extended !== 17)
      $fatal(1, "extended was %0d, expected 17", holder.extended);
    if (holder.inherited !== 17)
      $fatal(1, "inherited was %0d, expected 17", holder.inherited);
    if (settings_pkg::first !== 6 || settings_pkg::second !== 61)
      $fatal(1, "a package's variables were %0d and %0d, expected 6 and 61",
             settings_pkg::first, settings_pkg::second);
    if (settings_pkg::Derived #(int)::copy !== 7)
      $fatal(1, "a package's copied was %0d, expected 7",
             settings_pkg::Derived #(int)::copy);
    if (settings_pkg::Derived #(int)::read !== 9)
      $fatal(1, "a package's read was %0d, expected 9",
             settings_pkg::Derived #(int)::read);
    if (settings_pkg::Reader #(int)::copy !== 11)
      $fatal(1, "a package's read_later was %0d, expected 11",
             settings_pkg::Reader #(int)::copy);
    $display("All checks passed");
  end
endmodule
