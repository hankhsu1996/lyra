// What a generic class declares, each specialization declares for itself (LRM
// 8.25): a class inside it with static properties of its own (LRM 8.23), an
// enumeration, a structure and a typedef another scope names through the
// specialization, and its methods. One specialization may name others of the
// same class, down to itself, and two of one class may be named by one body: a
// function of the package, one initializing a variable of it (LRM 10.5), or a
// method of a class given the type they share.
package lib;
  class A;
    int v = 1;
  endclass

  class B;
    int v = 2;
    logic [40:0] pad;
  endclass

  class Tool #(type T = A, string Name = "t", int Width = 4);
    typedef enum logic [Width-1:0] {OFF, ON = Width} mode_e;
    typedef struct {mode_e mode; T held; logic [Width-1:0] bits;} record_t;
    typedef T held_t;

    mode_e mode = ON;

    // Takes no value of its own, since the package variable below may be given
    // its value before or after a property here would be.
    class Nested;
      static int made;
      T held;

      function new(T held);
        this.held = held;
        made++;
      endfunction

      function string text();
        return $sformatf("%s%0d", Name, held.v * 10 + made);
      endfunction
    endclass

    static function mode_e flip(mode_e m);
      return m == ON ? OFF : ON;
    endfunction

    static function string nest();
      T t = new;
      Nested n = new(t);
      return n.text();
    endfunction

    static function record_t filled(T t);
      filled.mode = ON;
      filled.held = t;
      filled.bits = '1;
    endfunction
  endclass

  // Names the specialization one below it, down to zero.
  class Down #(int N = 0);
    static int hits = 0;

    static function int digits();
      hits++;
      if (N > 0) return Down #(N > 0 ? N - 1 : 0)::digits() * 10 + N;
      return 0;
    endfunction
  endclass

  class Counted #(type T = int, int K = 0);
    static int uses = 0;

    static function int use_it();
      uses++;
      return $bits(T) * 100 + K * 10 + uses;
    endfunction
  endclass

  class TwoOfOne #(type T = int);
    static function int sum();
      return Counted #(T, 1)::use_it() + Counted #(T, 2)::use_it() * 10000;
    endfunction
  endclass

  function string both();
    return {Tool #(A, "a")::nest(), Tool #(B, "b", 7)::nest()};
  endfunction

  string first = both();
endpackage

module Top;
  import lib::*;

  typedef Tool #(A, "a") ToolA;
  typedef Tool #(B, "b", 7) ToolB;

  ToolA::record_t record_a;
  ToolB::record_t record_b;
  ToolB::mode_e mode_b;
  ToolB::held_t held_b;

  initial begin
    automatic A a = new;
    automatic B b = new;
    automatic int sum;

    if (first != "a11b21")
      $fatal(1, "a package variable began as '%s', expected 'a11b21'", first);
    if (ToolA::nest() != "a12" || ToolA::Nested::made !== 2 ||
        ToolB::Nested::made !== 1)
      $fatal(1, "nested classes made %0d and %0d, expected 2 and 1",
             ToolA::Nested::made, ToolB::Nested::made);

    record_a = ToolA::filled(a);
    record_b = ToolB::filled(b);
    held_b = record_b.held;
    if (record_a.held != a || held_b != b)
      $fatal(1, "a structure holds the handle put in it");
    if (record_a.bits !== 4'hf || record_b.bits !== 7'h7f)
      $fatal(1, "bits were %h and %h, expected f and 7f", record_a.bits,
             record_b.bits);
    if (record_a.mode !== 4 || record_b.mode !== 7 || record_b.mode.name() != "ON")
      $fatal(1, "modes were %0d and %0d, expected 4 and 7", record_a.mode,
             record_b.mode);
    mode_b = ToolB::flip(record_b.mode);
    if (mode_b.name() != "OFF" || $bits(mode_b) != 7)
      $fatal(1, "flipped to %s of %0d bits, expected OFF of 7", mode_b.name(),
             $bits(mode_b));

    if (Down #(3)::digits() !== 123)
      $fatal(1, "each specialization calls the one below it");
    if (Down #(1)::digits() !== 1 || Down #(3)::hits !== 1 ||
        Down #(1)::hits !== 2 || Down #(0)::hits !== 2)
      $fatal(1, "hits were %0d, %0d and %0d, expected 1, 2 and 2",
             Down #(3)::hits, Down #(1)::hits, Down #(0)::hits);

    sum = TwoOfOne #(int)::sum();
    if (sum !== 3211 + 32210000)
      $fatal(1, "two of one class gave %0d, expected 32213211", sum);
    sum = TwoOfOne #(byte)::sum();
    if (sum !== 811 + 8210000)
      $fatal(1, "two of another gave %0d, expected 8210811", sum);
    if (Counted #(int, 1)::uses !== 1 || Counted #(byte, 2)::uses !== 1)
      $fatal(1, "each of them counts its own uses");
    $display("All checks passed");
  end
endmodule
