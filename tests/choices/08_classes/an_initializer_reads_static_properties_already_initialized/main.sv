// The standard orders no static initializer against another (LRM 10.5), so an
// instance's variable initializer reading a static property of a class the
// instance declares may see it initialized or still at its default, and so
// may a static initializer reading a package's variable (LRM 26.2), one
// reading a static property of the class its class extends, or one reading a
// static property of another class its class names. Lyra initializes every
// package first, then the static properties of the classes the design's
// instances declare or are types of, each after those of the classes it
// extends and the classes it names, then the instances' own variables, so
// every read here sees the value.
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
endpackage

interface Port;
  typedef enum { A, B } e;
endinterface

module Holder (Port p);
  class Counter;
    static int start = settings_pkg::base + 2;
  endclass

  int read_at_declaration = Counter::start;
  int copied = settings_pkg::Derived #(p.e)::copy;
  int read = settings_pkg::Derived #(p.e)::read;
  int read_later = settings_pkg::Reader #(p.e)::copy;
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
    $display("All checks passed");
  end
endmodule
