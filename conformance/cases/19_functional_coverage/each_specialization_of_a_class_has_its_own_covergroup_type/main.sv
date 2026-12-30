// Each specialization of a parameterized class is a type of its own, with what
// it declares apart from every other's (LRM 8.25), so the covergroup it embeds
// (LRM 19.4) is a type of its own too: what is sampled through one counts
// toward the type coverage (LRM 19.8) of that one alone. That holds where the
// specializations differ by a type, by a value, by what a class declared inside
// them is declared in, or only by the instance whose class is their argument,
// since a class each instance of a module declares is a type of each (LRM 6.22).
package lib;
  class A;
    static function int pick();
      return 1;
    endfunction
  endclass

  class B;
    static function int pick();
      return 2;
    endfunction
  endclass

  class Holder #(type T = A, int N = 1);
    static int shared;
    int value;

    covergroup cg;
      from_object: coverpoint value {
        bins low = {[0:1]};
        bins high = {[2:3]};
      }
      from_static: coverpoint shared {
        bins one = {1};
        bins two = {2};
      }
      from_argument: coverpoint T::pick() {
        bins one = {1};
        bins two = {2};
      }
    endgroup

    function new();
      cg = new;
    endfunction

    class Inner;
      int value;

      covergroup cg;
        from_object: coverpoint value {
          bins low = {[0:1]};
          bins high = {[2:3]};
        }
      endgroup

      function new();
        cg = new;
      endfunction
    endclass
  endclass
endpackage

module Leaf #(int Picked = 1);
  import lib::*;

  class Local;
    static function int pick();
      return Picked;
    endfunction
  endclass

  Holder #(Local) holder = new;

  function automatic void sample(int value);
    holder.value = value;
    holder.cg.sample();
  endfunction

  function automatic real of_object();
    return holder.cg.from_object.get_coverage();
  endfunction

  function automatic real of_argument();
    return holder.cg.from_argument.get_coverage();
  endfunction
endmodule

module Top;
  import lib::*;

  Leaf #(1) one ();
  Leaf #(2) two ();

  function automatic void check(string what, real got, real expected);
    if (got != expected) $fatal(1, "%s: %0f, expected %0f", what, got, expected);
  endfunction

  initial begin
    Holder #(A, 1) first;
    Holder #(B, 1) other_type;
    Holder #(A, 2) other_value;
    Holder #(A, 1)::Inner inner;
    Holder #(A, 2)::Inner other_inner;
    first = new;
    other_type = new;
    other_value = new;
    inner = new;
    other_inner = new;

    // Static properties and what the argument supplies are each
    // specialization's own.
    Holder #(A, 1)::shared = 1;
    Holder #(B, 1)::shared = 2;
    first.value = 0;
    first.cg.sample();
    other_type.value = 1;
    other_type.cg.sample();
    other_type.value = 2;
    other_type.cg.sample();

    check("first, object", first.cg.from_object.get_coverage(), 50.0);
    check("other type, object", other_type.cg.from_object.get_coverage(), 100.0);
    check("other value, object", other_value.cg.from_object.get_coverage(), 0.0);
    check("first, static", first.cg.from_static.get_coverage(), 50.0);
    check("other type, static", other_type.cg.from_static.get_coverage(), 50.0);
    check("first, argument", first.cg.from_argument.get_coverage(), 50.0);
    check("other type, argument", other_type.cg.from_argument.get_coverage(), 50.0);
    check("first", first.cg.get_coverage(), 50.0);
    check("other value", other_value.cg.get_coverage(), 0.0);

    inner.value = 0;
    inner.cg.sample();
    check("inner", inner.cg.get_coverage(), 50.0);
    check("other inner", other_inner.cg.get_coverage(), 0.0);
    other_inner.value = 1;
    other_inner.cg.sample();
    other_inner.value = 3;
    other_inner.cg.sample();
    check("inner after the other", inner.cg.get_coverage(), 50.0);
    check("other inner after it", other_inner.cg.get_coverage(), 100.0);

    one.sample(0);
    two.sample(1);
    two.sample(2);
    check("one instance", one.of_object(), 50.0);
    check("the other instance", two.of_object(), 100.0);
    check("one instance, argument", one.of_argument(), 50.0);
    check("the other instance, argument", two.of_argument(), 50.0);

    $display("All checks passed");
  end
endmodule
