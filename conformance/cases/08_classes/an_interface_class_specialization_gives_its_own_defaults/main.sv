// A method an interface class declares may give a formal a default, a constant
// expression evaluated in the scope of that declaration (LRM 8.26.8), so where
// the interface class is generic it is the value that specialization gives it
// (LRM 8.25). A call through a handle of the interface class that leaves the
// formal out passes it (LRM 13.5.3), wherever the call is written: a
// procedure, a class naming the specialization by a parameter of its own or
// given it as a type, and a function an `always_comb` follows.
package lib;
  interface class Fixed;
    pure virtual function int show(int a, int x = 4);
  endclass

  interface class Shown #(int N = 1);
    pure virtual function int show(int a, int x = N, int y = N * 2);
    pure virtual task later(output int o, input int after = N);
  endclass

  interface class Both #(int N = 1) extends Shown #(N);
    pure virtual function string name(string s = "both");
  endclass

  class One implements Fixed;
    virtual function int show(int a, int x = 4);
      return a * 100 + x;
    endfunction
  endclass

  class Two #(int N = 1) implements Both #(N);
    virtual function int show(int a, int x = N, int y = N * 2);
      return a * 10000 + x * 100 + y;
    endfunction

    virtual task later(output int o, input int after = N);
      #(after) o = after;
    endtask

    virtual function string name(string s = "both");
      return s;
    endfunction
  endclass

  class Given #(type T = Fixed);
    static function int show(T h);
      return h.show(2);
    endfunction
  endclass

  class Named #(int N = 1);
    static function int show(Shown #(N) h);
      return h.show(3);
    endfunction

    static function int one_given(Shown #(N) h);
      return h.show(3, 9);
    endfunction
  endclass
endpackage

module Top;
  import lib::*;

  One one = new;
  Two #(5) five = new;
  Two #(6) six = new;
  Shown #(5) shown_five;
  Both #(6) both_six;
  int follows = 0;
  int followed;

  function int shows(int a);
    return shown_five == null ? 0 : shown_five.show(a);
  endfunction
  always_comb followed = shows(follows);

  function automatic void expect_int(string what, int got, int wanted);
    if (got !== wanted) $fatal(1, "%s gave %0d, expected %0d", what, got, wanted);
  endfunction

  initial begin
    automatic int o = 0;
    shown_five = five;
    both_six = six;
    expect_int("a call of a specialization's", shown_five.show(1), 10510);
    expect_int("a call of an inherited one", both_six.show(1), 10612);
    expect_int("one formal given", both_six.show(1, 2), 10212);
    if (both_six.name() != "both")
      $fatal(1, "named '%s', expected 'both'", both_six.name());

    expect_int("a class given one that is not generic",
               Given #(Fixed)::show(one), 204);
    expect_int("a class given a specialization",
               Given #(Shown #(5))::show(five), 20510);
    expect_int("a class given another", Given #(Both #(6))::show(six), 20612);
    expect_int("a class naming one", Named #(5)::show(five), 30510);
    expect_int("a class naming another", Named #(6)::show(six), 30612);
    expect_int("a class giving one formal", Named #(6)::one_given(six), 30912);

    shown_five.later(o);
    if (o !== 5 || $time !== 5)
      $fatal(1, "a task gave %0d at %0t, expected 5 at 5", o, $time);
    both_six.later(o);
    if (o !== 6 || $time !== 11)
      $fatal(1, "a task gave %0d at %0t, expected 6 at 11", o, $time);

    follows = 7;
    #1 expect_int("a function a procedure follows", followed, 70510);
    $display("All checks passed");
  end
endmodule
