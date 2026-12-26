// Each call of a context import starts a chain whose scope is the one its
// declaration stands in, whatever an earlier or an enclosing chain set, and
// when an exported subroutine returns to the foreign code that called it, that
// code's scope is what it was at the call (LRM 35.5.3, Annex H.9.2): neither
// what a nested import set, nor the scope the chain began with. An imported
// task that waits in exported tasks finds the same scope, and its own local
// variables, after the wait, though another instance's chain ran meanwhile
// (LRM 35.5.1.5). A foreign chain and the exports it calls may nest to any
// depth, each activation of an automatic function with its own variables.
module Leaf #(parameter int ID = 0);
  timeunit 1ns;
  timeprecision 1ns;

  import "DPI-C" context function int own_id();
  import "DPI-C" context function int id_in(
      input string other, output int was_first);
  import "DPI-C" context function int nest(
      input string outer, input string inner, output int scope_kept);
  import "DPI-C" context function int set_and_ask(input string to);
  import "DPI-C" function void no_context();
  import "DPI-C" context task work(
      input int first_wait, input int second_wait, output int total);

  export "DPI-C" function leaf_id;
  export "DPI-C" function call_inner;
  export "DPI-C" task wait_for;
  export "DPI-C" task wait_for_event;
  export "DPI-C" task wait_for_level;

  event go;
  bit level;

  function automatic int leaf_id();
    return ID;
  endfunction

  function automatic int call_inner(input string to);
    int answer;
    answer = set_and_ask(to);
    no_context();
    return answer;
  endfunction

  task automatic wait_for(input int n);
    #n;
  endtask

  task automatic wait_for_event();
    @(go);
  endtask

  task automatic wait_for_level();
    wait (level);
  endtask
endmodule

module Top;
  timeunit 1ns;
  timeprecision 1ns;

  Leaf #(.ID(1)) a ();
  Leaf #(.ID(2)) b ();
  Leaf #(.ID(3)) c ();

  import "DPI-C" context function int foreign_factorial(input int n);
  export "DPI-C" function factorial;

  function automatic int factorial(input int n);
    int mine;
    mine = n;
    if (n <= 1) return 1;
    return foreign_factorial(n - 1) * mine;
  endfunction

  int flag, total_a, total_b;
  longint start, ended_a, ended_b;

  function automatic void check(string what, longint got, longint want);
    if (got !== want) $fatal(1, "%s was %0d, expected %0d", what, got, want);
  endfunction

  initial begin
    check("the first chain", a.own_id(), 1);
    check("a chain that set another scope", a.id_in("Top.b", flag), 2);
    check("the scope svSetScope replaced", flag, 1);
    check("the next chain", a.own_id(), 1);

    // One digit each: the inner chain before and after it sets a scope, and
    // the outer one after the exported function returned.
    flag = -1;
    check("the outer chain setting nothing", a.nest("", "Top.b", flag), 121);
    check("the scope handle kept", flag, 1);
    flag = -1;
    check("the outer chain set", a.nest("Top.b", "Top.c", flag), 232);
    check("the scope handle kept", flag, 1);
    check("another instance's chain", c.own_id(), 3);

    check("a chain six deep", factorial(6), 720);

    start = $time;
    fork
      begin
        a.work(10, 20, total_a);
        ended_a = $time - start;
      end
      begin
        b.work(4, 7, total_b);
        ended_b = $time - start;
      end
      begin
        #40;
        ->a.go;
        #1 ->b.go;
        #2 b.level = 1;
        #2 a.level = 1;
      end
    join
    // The waits, the answers of four exports, and 1000 where the scope held.
    check("the first instance's task", total_a, 1000 + 30 + 1111);
    check("the second instance's task", total_b, 1000 + 11 + 2222);
    check("the time the first took", ended_a, 45);
    check("the time the second took", ended_b, 43);
    $display("All checks passed");
  end
endmodule
