// An always_comb is sensitive to what a function it calls reads (LRM
// 9.2.2.2.1), whatever function that one calls in turn. Each specialization of
// a parameterized class has static properties of its own (LRM 8.25), so where a
// static method of one specialization calls a static method of another -- by
// name, or as the class it extends -- what is read is the property of the
// specialization the called method is of, and a write of that property runs the
// procedure again.
package P;
  class Store #(int N = 0);
    static int unused;
    static int held;

    static function int get();
      return held + N;
    endfunction
  endclass

  class Caller #(int N = 0);
    static int own;

    static function int get();
      return Store#(N + 1)::get();
    endfunction
  endclass

  class Child #(int N = 0) extends Store#(N + 10);
    static int own;

    static function int inherited();
      return get();
    endfunction
  endclass

  class Farther #(int N = 0);
    static int own;

    static function int get();
      return Caller#(N + 1)::get();
    endfunction
  endclass
endpackage

module Top;
  int by_name, by_name_again, inherited, twice_removed;

  always_comb by_name = P::Caller#(1)::get();
  always_comb by_name_again = P::Caller#(2)::get();
  always_comb inherited = P::Child#(1)::inherited();
  always_comb twice_removed = P::Farther#(1)::get();

  initial begin
    #1;
    if (by_name !== 2) $fatal(1, "by_name began as %0d, expected 2", by_name);
    if (by_name_again !== 3)
      $fatal(1, "by_name_again began as %0d, expected 3", by_name_again);
    if (inherited !== 11)
      $fatal(1, "inherited began as %0d, expected 11", inherited);
    if (twice_removed !== 3)
      $fatal(1, "twice_removed began as %0d, expected 3", twice_removed);

    P::Store#(2)::held = 100;
    #1;
    if (by_name !== 102)
      $fatal(1, "a write of the called method's property left by_name at %0d, expected 102",
             by_name);
    if (by_name_again !== 3)
      $fatal(1, "a write of another specialization's property moved by_name_again to %0d",
             by_name_again);

    P::Store#(3)::held = 200;
    #1;
    if (by_name !== 102)
      $fatal(1, "a write of another specialization's property moved by_name to %0d",
             by_name);
    if (by_name_again !== 203)
      $fatal(1, "a write of the called method's property left by_name_again at %0d, expected 203",
             by_name_again);
    if (twice_removed !== 203)
      $fatal(1, "a write two calls away left twice_removed at %0d, expected 203",
             twice_removed);

    P::Store#(11)::held = 300;
    #1;
    if (inherited !== 311)
      $fatal(1, "a write of the inherited method's property left inherited at %0d, expected 311",
             inherited);
    $display("All checks passed");
  end
endmodule
