// The implicit list of an always_comb leaves out any expansion of a variable
// declared within the block or within any function called within the block
// (LRM 9.2.2.2.1 a), and always_latch follows the same rules (LRM 9.2.2.3). A
// static variable of a function lives from time zero and can be written from
// another process by a hierarchical name (LRM 6.21, 23.6), but a change to one
// does not run a block that calls the function. That holds wherever the
// function is declared -- in the module, in a package, in a child instance or a
// generate block reached by a hierarchical call, in an interface reached
// through a port, or as a static method named through its class -- however the
// function is declared, automatic or calling itself, and wherever the variable
// sits in it: in the function's own scope, in a named block inside it, as a
// formal of a static function, in a function the called function calls in
// turn, or in a function the default of an omitted argument calls, a default's
// own default included, which is called within the block like any other and
// whose reads are read by the block (LRM 13.5.3). A function's variable is left
// out even where the block reads it itself by a hierarchical name, and even
// where the function never reads it; a variable the block declares is left out
// even where a function it calls reads it. A variable of a function the block
// names but never calls is read like any other. Every other block also reads a
// variable of the module written once after the functions' variables, so a
// block that leaves those out runs exactly once more.
//
// Collecting the list runs nothing (LRM 9.2.2.2.1 asks only what is read), so
// a block whose omitted argument takes an element off a queue takes one each
// time it runs and none for its list.
//
// The exception is for the list alone. A wait on the value of the same function
// in another process ends when the variable changes, since what it waits on is
// the function's value (LRM 9.4.3).
package Lib;
  function int scaled(int x);
    static int factor = 1;
    return x * factor;
  endfunction
endpackage

class Counter;
  static function int current();
    static int count = 0;
    return count;
  endfunction
endclass

module Child;
  function int own_level();
    static int level = 0;
    return level;
  endfunction
endmodule

interface Port;
  function int own();
    static int through_port = 0;
    return through_port;
  endfunction
endinterface

module Reader (Port p, input int poke);
  int runs = 0;
  int r = 0;
  always_comb begin
    runs++;
    r = p.own() + poke;
  end
endmodule

module Top;
  int poke = 0;

  Child child ();
  Port port ();
  Reader reader (.p(port), .poke(poke));

  if (1) begin : gen
    function int in_gen();
      static int held_in_gen = 0;
      return held_in_gen;
    endfunction
  end

  function int plain();
    static int held = 0;
    return held;
  endfunction

  function int one_element();
    static int cells[2] = '{0, 0};
    return cells[1];
  endfunction

  function int in_a_block();
    begin : inner
      static int nested = 0;
      return nested;
    end
  endfunction

  function int callee();
    static int deep = 0;
    return deep;
  endfunction

  function int caller();
    return callee();
  endfunction

  function int unread();
    static int aside = 0;
    return 0;
  endfunction

  function int never_called();
    static int named = 0;
    return 0;
  endfunction

  function automatic int automatic_with_static();
    static int stays = 0;
    return stays;
  endfunction

  function int countdown(int n);
    static int at_bottom = 0;
    return n <= 0 ? at_bottom : countdown(n - 1);
  endfunction

  function int peek_own();
    return mine.kept_here;
  endfunction

  int read_through_default = 0;

  function int from_a_default();
    static int kept_by_default = 0;
    return read_through_default + kept_by_default;
  endfunction

  function int defaulted(int a = from_a_default());
    return a;
  endfunction

  function int deepest();
    static int under_two = 0;
    return under_two;
  endfunction

  function int middle(int b = deepest());
    return b;
  endfunction

  function int outer(int a = middle());
    return a;
  endfunction

  int pending[$] = '{1, 2, 3};

  function int take(int a = pending.pop_front());
    return a;
  endfunction

  int runs_plain, runs_element, runs_block, runs_nested_call, runs_package;
  int runs_class, runs_child, runs_formal, runs_unread, runs_uncalled;
  int runs_own, runs_latch, runs_default, at_default_read, runs_automatic;
  int runs_countdown, runs_gen, runs_peek, runs_nested_default, runs_take;
  int before_plain, before_element, before_block, before_nested_call;
  int before_package, before_class, before_child, before_formal;
  int before_unread, before_uncalled, before_own, before_latch;
  int before_default, before_automatic, before_countdown, before_gen;
  int before_peek, before_nested_default, before_port;
  int r_plain, r_element, r_block, r_nested_call, r_package, r_class;
  int r_child, r_formal, r_unread, r_uncalled, r_own, r_latch, r_default;
  int r_automatic, r_countdown, r_gen, r_peek, r_nested_default, r_take;
  int waited_at = -1;

  always_comb begin
    runs_plain++;
    r_plain = plain() + poke;
  end

  always_comb begin
    runs_element++;
    r_element = one_element() + poke;
  end

  always_comb begin
    runs_block++;
    r_block = in_a_block() + poke;
  end

  always_comb begin
    runs_nested_call++;
    r_nested_call = caller() + poke;
  end

  always_comb begin
    runs_package++;
    r_package = Lib::scaled(2) + poke;
  end

  always_comb begin
    runs_class++;
    r_class = Counter::current() + poke;
  end

  always_comb begin
    runs_child++;
    r_child = child.own_level() + poke;
  end

  always_comb begin
    runs_formal++;
    r_formal = Lib::scaled(3) + Lib::scaled.x + poke;
  end

  always_comb begin
    runs_unread++;
    r_unread = unread() + unread.aside + poke;
  end

  always_comb begin
    runs_uncalled++;
    r_uncalled = never_called.named;
  end

  always_comb begin : own
    static int kept = 0;
    runs_own++;
    r_own = kept + poke;
  end

  always_latch begin
    runs_latch++;
    r_latch = plain() + poke;
  end

  always_comb begin
    runs_automatic++;
    r_automatic = automatic_with_static() + poke;
  end

  always_comb begin
    runs_countdown++;
    r_countdown = countdown(3) + poke;
  end

  always_comb begin
    runs_gen++;
    r_gen = gen.in_gen() + poke;
  end

  always_comb begin : mine
    static int kept_here = 0;
    runs_peek++;
    r_peek = peek_own() + poke;
  end

  always_comb begin
    runs_default++;
    r_default = defaulted() + from_a_default.kept_by_default;
  end

  always_comb begin
    runs_nested_default++;
    r_nested_default = outer() + poke;
  end

  always_comb begin
    runs_take++;
    r_take = take();
  end

  initial begin
    wait (plain() == 5);
    waited_at = $time;
  end

  initial begin
    #1;
    before_plain = runs_plain;
    before_element = runs_element;
    before_block = runs_block;
    before_nested_call = runs_nested_call;
    before_package = runs_package;
    before_class = runs_class;
    before_child = runs_child;
    before_formal = runs_formal;
    before_unread = runs_unread;
    before_uncalled = runs_uncalled;
    before_own = runs_own;
    before_latch = runs_latch;
    before_default = runs_default;
    before_automatic = runs_automatic;
    before_countdown = runs_countdown;
    before_gen = runs_gen;
    before_peek = runs_peek;
    before_nested_default = runs_nested_default;
    before_port = reader.runs;
    plain.held = 5;
    one_element.cells[1] = 5;
    in_a_block.inner.nested = 5;
    callee.deep = 5;
    Lib::scaled.factor = 5;
    Counter::current.count = 5;
    child.own_level.level = 5;
    Lib::scaled.x = 5;
    unread.aside = 5;
    never_called.named = 5;
    own.kept = 5;
    from_a_default.kept_by_default = 5;
    automatic_with_static.stays = 5;
    countdown.at_bottom = 5;
    gen.in_gen.held_in_gen = 5;
    mine.kept_here = 5;
    deepest.under_two = 5;
    port.own.through_port = 5;
    #1;
    poke = 1;
    at_default_read = runs_default;
    read_through_default = 1;
    #1;
  end

  final begin
    if (runs_plain - before_plain !== 1)
      $fatal(1, "a block calling a function with a static variable ran %0d times, expected 1",
             runs_plain - before_plain);
    if (runs_element - before_element !== 1)
      $fatal(1, "a block calling a function with a static array ran %0d times, expected 1",
             runs_element - before_element);
    if (runs_block - before_block !== 1)
      $fatal(1, "a block calling a function with a static in a block ran %0d times, expected 1",
             runs_block - before_block);
    if (runs_nested_call - before_nested_call !== 1)
      $fatal(1, "a block calling a function that calls one with a static ran %0d times, expected 1",
             runs_nested_call - before_nested_call);
    if (runs_package - before_package !== 1)
      $fatal(1, "a block calling a package function with a static ran %0d times, expected 1",
             runs_package - before_package);
    if (runs_class - before_class !== 1)
      $fatal(1, "a block calling a static method with a static ran %0d times, expected 1",
             runs_class - before_class);
    if (runs_child - before_child !== 1)
      $fatal(1, "a block calling a child's function with a static ran %0d times, expected 1",
             runs_child - before_child);
    if (runs_formal - before_formal !== 1)
      $fatal(1, "a block naming a static function's formal ran %0d times, expected 1",
             runs_formal - before_formal);
    if (runs_unread - before_unread !== 1)
      $fatal(1, "a block naming a called function's variable ran %0d times, expected 1",
             runs_unread - before_unread);
    if (runs_uncalled - before_uncalled !== 1)
      $fatal(1, "a variable of a function never called ran the block %0d times, expected 1",
             runs_uncalled - before_uncalled);
    if (r_uncalled !== 5)
      $fatal(1, "a variable of a function never called read %0d, expected 5", r_uncalled);
    if (runs_own - before_own !== 1)
      $fatal(1, "a block with its own static variable ran %0d times, expected 1",
             runs_own - before_own);
    if (runs_latch - before_latch !== 1)
      $fatal(1, "an always_latch calling a function with a static ran %0d times, expected 1",
             runs_latch - before_latch);
    if (runs_automatic - before_automatic !== 1)
      $fatal(1, "a block calling an automatic function's static ran %0d times, expected 1",
             runs_automatic - before_automatic);
    if (runs_countdown - before_countdown !== 1)
      $fatal(1, "a block calling a function that calls itself ran %0d times, expected 1",
             runs_countdown - before_countdown);
    if (runs_gen - before_gen !== 1)
      $fatal(1, "a block calling a generate block's function ran %0d times, expected 1",
             runs_gen - before_gen);
    if (reader.runs - before_port !== 1)
      $fatal(1, "a block calling a function through an interface port ran %0d times, expected 1",
             reader.runs - before_port);
    if (runs_peek - before_peek !== 1)
      $fatal(1, "a block's own static a function it calls reads ran it %0d times, expected 1",
             runs_peek - before_peek);
    if (at_default_read - before_default !== 0)
      $fatal(1, "a static variable of a function a default calls ran the block %0d times, expected 0",
             at_default_read - before_default);
    if (runs_default - at_default_read !== 1)
      $fatal(1, "a variable a function a default calls reads ran the block %0d times, expected 1",
             runs_default - at_default_read);
    if (runs_nested_default - before_nested_default !== 1)
      $fatal(1, "a static of a function a default's default calls ran the block %0d times, expected 1",
             runs_nested_default - before_nested_default);
    if (runs_take !== 1)
      $fatal(1, "a block whose default takes an element off a queue ran %0d times, expected 1",
             runs_take);
    if (pending.size() !== 2)
      $fatal(1, "a default took the queue down to %0d elements, expected 2",
             pending.size());
    if (waited_at !== 1)
      $fatal(1, "a wait on the function's value ended at %0d, expected 1", waited_at);
    $display("All checks passed");
  end
endmodule
