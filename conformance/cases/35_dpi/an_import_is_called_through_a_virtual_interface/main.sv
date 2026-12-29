// Declaring an import defines a subroutine of its scope (LRM 35.5.4), and every
// component of an interface instance is reached through a virtual interface
// holding it (LRM 25.9), so an import an interface declares is called that way
// too. A context import then observes the instance the handle holds (LRM
// 35.5.3), an export it calls back is that instance's, and a default the call
// leaves is evaluated in that instance (LRM 13.5.3). The handle is any variable
// of the type: a module's, a class property, one that selects a modport, or an
// element of an array, whose index the call evaluates once. An argument is any
// expression, the sampled value of a clocking block's input included, which is
// what the block samples of its signal (LRM 16.5.1).
interface Inner;
  timeunit 1ns;
  timeprecision 1ns;

  import "DPI-C" context function string where_am_i();
endinterface

interface Bus;
  timeunit 1ns;
  timeprecision 1ns;

  int base = 0;
  int landed = 0;
  Inner inner ();

  import "DPI-C" function int add(input int a, input int b);
  import "DPI-C" add = function int add_base(input int a, input int b = base);
  import "DPI-C" context function string where_am_i();
  import "DPI-C" context function int ask_with(input int a = base);
  import "DPI-C" context function void fill(output int o = landed);
  import "DPI-C" context task wait_and_ask(input int n, output int answer);
  import "DPI-C" context task wait_by_default(
      input int n = base, output int answer = landed);

  export "DPI-C" function own_base;
  function int own_base();
    return base;
  endfunction

  export "DPI-C" task nap;
  task automatic nap(input int n);
    #n;
  endtask

  modport view(import where_am_i, import wait_and_ask);
endinterface

class Driver;
  virtual Bus bus;
  function new(virtual Bus given);
    bus = given;
  endfunction
  function string place();
    return bus.where_am_i();
  endfunction
  task run(input int n, output int answer);
    bus.wait_and_ask(n, answer);
  endtask
endclass

module Top;
  timeunit 1ns;
  timeprecision 1ns;

  Bus one ();
  Bus two ();
  virtual Bus held;
  virtual Bus.view seen;
  virtual Bus several[2];
  int indexed = 0;
  int answer;
  int answer_beside;
  longint start;

  bit clk;
  int watched = 4;
  clocking cb @(posedge clk);
    input watched;
  endclocking

  function automatic int next_index();
    indexed++;
    return 1;
  endfunction

  function automatic void check(string what, longint got, longint want);
    if (got !== want) $fatal(1, "%s was %0d, expected %0d", what, got, want);
  endfunction

  function automatic void check_place(string what, string got, string want);
    if (got != want) $fatal(1, "%s was '%s', expected '%s'", what, got, want);
  endfunction

  initial begin
    automatic Driver driver = new(two);
    one.base = 5;
    two.base = 8;
    several = '{one, two};

    held = one;
    check("a plain import", held.add(3, 4), 7);
    check("a default of the first instance", held.add_base(1), 6);
    check("a context import's default", held.ask_with(), 505);
    check_place("the first instance", held.where_am_i(), "Top.one");
    check_place("an instance inside it", held.inner.where_am_i(),
                "Top.one.inner");
    held.fill();
    check("an output's default", one.landed, 77);
    held = two;
    check("a default of the second instance", held.add_base(1), 9);
    check("the second's context import", held.ask_with(1), 108);
    check_place("the second instance", held.where_am_i(), "Top.two");
    check("the output of an instance not called", two.landed, 0);
    check_place("a class property", driver.place(), "Top.two");
    seen = one;
    check_place("a modport's view", seen.where_am_i(), "Top.one");

    check("an array element", several[next_index()].add(20, 3), 23);
    check("evaluations of its index", indexed, 1);
    check("an element's default", several[next_index()].ask_with(), 808);
    check("evaluations of that index", indexed, 2);
    several[next_index()].fill();
    check("evaluations of an index beside an output", indexed, 3);
    check("an element's output", two.landed, 77);
    several[next_index()].wait_by_default();
    check("evaluations of a task's index", indexed, 4);
    check("the time a task's default gave", $time, 8);
    check("a task's output default", two.landed, 8);

    start = $time;
    fork
      seen.wait_and_ask(2, answer);
      driver.run(3, answer_beside);
      #1 seen = null;
    join
    check("the first instance's task", answer, 5);
    check("the second instance's task", answer_beside, 8);
    check("the time they took", $time - start, 3);

    #1 check("a sampled clocking input", held.add($sampled(cb.watched), 1), 5);
    $display("All checks passed");
  end
endmodule
