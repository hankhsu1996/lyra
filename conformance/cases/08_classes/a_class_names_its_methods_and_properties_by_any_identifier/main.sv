// A simple identifier that is no keyword is free for any declaration (LRM 5.6),
// so what a class calls its methods and static properties changes nothing of
// how it is made or initialized: a static property takes the value its
// declaration assigns before any procedure starts (LRM 8.9, 10.5), and a call
// runs the method it names (LRM 8.6, 8.10). That holds for a class of a
// package, for each specialization of a parameterized class (LRM 8.25), and
// for a class a module declares, in each instance of the module (LRM 6.22).
package lib;
  int calls = 0;

  class Base;
  endclass

  class Plain extends Base;
    static int prepare_count = 3;
    static int instances = 4;
    int copy = 5;

    static function void initialize();
      calls = calls + 1;
    endfunction

    static function int activate(int by);
      return prepare_count + by;
    endfunction

    function int link();
      return copy + 1;
    endfunction

    function int prepare(int a, int b);
      return a * b + copy;
    endfunction
  endclass

  class Generic #(type T = int, int Step = 1);
    static int prepare_count = 3 * Step;
    static int instances = 3 * Step + 1;
    T copy;

    static function void initialize();
      calls = calls + Step;
    endfunction

    static function int activate(int by);
      return prepare_count + by;
    endfunction

    function int link();
      return $bits(copy) + Step;
    endfunction

    function int prepare(int a, int b);
      return a * b + Step;
    endfunction
  endclass
endpackage

module Holder #(int P = 1) ();
  typedef logic [P-1:0] Row;

  class Local;
    static int prepare_count = 3 * P;
    static int instances = 3 * P + 1;
    Row copy;

    static function void initialize();
      lib::calls = lib::calls + 10 * P;
    endfunction

    static function int activate(int by);
      return prepare_count + by;
    endfunction

    function int link();
      return $bits(copy) + 1;
    endfunction

    function int prepare(int a, int b);
      return a * b + P;
    endfunction
  endclass

  function automatic void check();
    Local made;
    made = new;
    if (Local::prepare_count != 3 * P) $fatal(1, "Local prepare_count %0d", Local::prepare_count);
    if (Local::instances != 3 * P + 1) $fatal(1, "Local instances %0d", Local::instances);
    if (Local::activate(4) != 3 * P + 4) $fatal(1, "Local activate");
    if (made.link() != P + 1) $fatal(1, "Local link");
    if (made.prepare(2, 3) != 6 + P) $fatal(1, "Local prepare");
    Local::initialize();
  endfunction
endmodule

module Top;
  import lib::*;

  Holder #(2) two ();
  Holder #(3) three ();

  initial begin
    Plain plain;
    Generic #(byte, 2) narrow;
    Generic #(int, 5) wide;
    plain = new;
    narrow = new;
    wide = new;

    if (calls != 0) $fatal(1, "a method ran uncalled: %0d", calls);

    if (Plain::prepare_count != 3) $fatal(1, "Plain prepare_count");
    if (Plain::instances != 4) $fatal(1, "Plain instances");
    if (Plain::activate(4) != 7) $fatal(1, "Plain activate");
    if (plain.link() != 6) $fatal(1, "Plain link");
    if (plain.prepare(2, 3) != 11) $fatal(1, "Plain prepare");

    if (Generic#(byte, 2)::prepare_count != 6) $fatal(1, "narrow prepare_count");
    if (Generic#(byte, 2)::instances != 7) $fatal(1, "narrow instances");
    if (Generic#(byte, 2)::activate(4) != 10) $fatal(1, "narrow activate");
    if (narrow.link() != 10) $fatal(1, "narrow link");
    if (narrow.prepare(2, 3) != 8) $fatal(1, "narrow prepare");

    if (Generic#(int, 5)::prepare_count != 15) $fatal(1, "wide prepare_count");
    if (Generic#(int, 5)::instances != 16) $fatal(1, "wide instances");
    if (Generic#(int, 5)::activate(4) != 19) $fatal(1, "wide activate");
    if (wide.link() != 37) $fatal(1, "wide link");
    if (wide.prepare(2, 3) != 11) $fatal(1, "wide prepare");

    Plain::initialize();
    if (calls != 1) $fatal(1, "Plain initialize: %0d", calls);
    Generic#(byte, 2)::initialize();
    if (calls != 3) $fatal(1, "narrow initialize: %0d", calls);
    Generic#(int, 5)::initialize();
    if (calls != 8) $fatal(1, "wide initialize: %0d", calls);

    two.check();
    if (calls != 28) $fatal(1, "two initialize: %0d", calls);
    three.check();
    if (calls != 58) $fatal(1, "three initialize: %0d", calls);
    $display("All checks passed");
  end
endmodule
