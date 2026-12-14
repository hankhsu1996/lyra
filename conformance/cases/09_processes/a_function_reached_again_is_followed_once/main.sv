// The implicit list of an always_comb or always_latch holds what is read
// within the block or within any function called within the block (LRM
// 9.2.2.2.1). It is a matter of the text, so a function's calls are followed
// whatever values its formals would hold, and the list is a set: a function
// reached again, by a call of its own, by a function it calls, or by a second
// path, reads nothing it did not read the first time. A program whose
// functions call each other in a cycle, more than once in a body, therefore has
// a list like any other, and runs.
//
// A function of a module is reached on the instance a call names (LRM 23.6), so
// one function called on two instances reads the variables of both. So does a
// static method of a class each instance declares as a type of its own (LRM
// 6.22), called with the class scope resolution operator, which the list
// follows as any function (LRM 9.2.2.2.1). A chain of functions is followed to
// its end however long it is: each instance of a module nesting a smaller one
// calls the function of the one it holds, and the innermost reads the variable
// the list waits on.
//
// The same holds of every other process that calls such functions: an initial
// procedure and a continuous assignment calling them run as their statements
// say.
package Service;
  int base;

  typedef class Registry;

  function automatic int lookup(int n);
    return n <= 0 ? base : (Registry::get(n - 1) + Registry::get(n - 2)) / 2;
  endfunction

  class Registry;
    static function int get(int n);
      return n <= 0 ? base : (lookup(n - 1) + lookup(n - 2)) / 2;
    endfunction
  endclass
endpackage

module Link #(int N = 0);
  if (N == 0) begin : step
    function automatic int follow();
      return Top.chain_end;
    endfunction
  end else begin : step
    Link #(N - 1) next ();

    function automatic int follow();
      return next.step.follow();
    endfunction
  end
endmodule

module Cell;
  int value;

  function automatic int get();
    return value;
  endfunction

  class Holder;
    static function int get();
      return value;
    endfunction
  endclass

  function automatic int held();
    return Holder::get();
  endfunction
endmodule

module Top;
  int branch_base;
  int ping_base;
  int spread_last;
  int ring_last;

  function automatic int branching(int n);
    return n <= 0 ? branch_base : (branching(n - 1) + branching(n - 2)) / 2;
  endfunction

  function automatic int pong(int n);
    return n <= 0 ? ping_base : (ping(n - 1) + ping(n - 2)) / 2;
  endfunction

  function automatic int ping(int n);
    return n <= 0 ? ping_base : (pong(n - 1) + pong(n - 2)) / 2;
  endfunction

  function automatic void spread(int n);
    spread_last = n;
    if (n > 0) begin
      spread(n - 1);
      spread(n - 2);
    end
  endfunction

  function automatic void ring_back(int n);
    ring_last = n;
    if (n > 0) begin
      ring(n - 1);
      ring(n - 2);
    end
  endfunction

  function automatic void ring(int n);
    ring_last = n;
    if (n > 0) begin
      ring_back(n - 1);
      ring_back(n - 2);
    end
  endfunction

  int from_branching;
  int from_ping;
  int from_service;
  int from_chain;
  int from_assign;
  int latched;
  logic enable;

  always_comb from_branching = branching(3);
  always_comb from_ping = ping(3);
  always_comb from_service = Service::lookup(3);
  int chain_end;
  Link #(70) chain ();

  always_comb from_chain = chain.step.follow();
  always_latch if (enable) latched = branching(3) + 1;
  int assign_depth = 2;
  // A continuous assignment evaluates again when an operand changes (LRM
  // 10.3.2), and a variable the function reads is none.
  assign from_assign = branching(assign_depth) + 2;

  Cell left ();
  Cell right ();
  int pair;

  always_comb pair = left.get() * 10 + right.get();
  int held_pair;

  always_comb held_pair = left.held() * 10 + right.held();

  int spread_seen;
  int ring_seen;

  initial begin
    spread(3);
    spread_seen = spread_last;
    ring(3);
    ring_seen = ring_last;
  end

  initial begin
    enable = 1'b1;
    left.value = 1;
    right.value = 2;
    #1;
    branch_base = 4;
    ping_base = 5;
    Service::base = 6;
    chain_end = 7;
    right.value = 3;
    assign_depth = 3;
    #1;
  end

  final begin
    if (spread_seen !== -1)
      $fatal(1, "a function calling itself twice left %0d, expected -1", spread_seen);
    if (ring_seen !== -1)
      $fatal(1, "two functions calling each other twice left %0d, expected -1", ring_seen);
    if (from_branching !== 4)
      $fatal(1, "a function calling itself twice left %0d, expected 4", from_branching);
    if (from_ping !== 5)
      $fatal(1, "two functions calling each other twice left %0d, expected 5", from_ping);
    if (from_service !== 6)
      $fatal(1, "a package function and a static method calling each other left %0d, expected 6",
             from_service);
    if (from_chain !== 7)
      $fatal(1, "the end of a chain of functions left %0d, expected 7", from_chain);
    if (latched !== 5)
      $fatal(1, "an always_latch calling a function calling itself left %0d, expected 5",
             latched);
    if (from_assign !== 6)
      $fatal(1, "a continuous assignment calling a function calling itself left %0d, expected 6",
             from_assign);
    if (pair !== 13)
      $fatal(1, "one function called on two instances left %0d, expected 13", pair);
    if (held_pair !== 13)
      $fatal(1, "a static method of a class each of two instances declares left %0d, expected 13",
             held_pair);
    $display("All checks passed");
  end
endmodule
