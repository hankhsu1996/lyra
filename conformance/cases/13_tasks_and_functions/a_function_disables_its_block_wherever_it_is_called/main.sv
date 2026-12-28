// A `disable` within a function may end a named block of that function, which
// goes on with the statement after the block (LRM 9.6.2), wherever the function
// is called from: by a process, by an initializer of a variable of a module, a
// package or a class, in a constructor, by a continuous assignment, in the
// condition of a `wait`, in a final procedure, or as a constant function call,
// which is evaluated at elaboration (LRM 13.4.3) -- as a parameter's value, a
// generate loop's bound and the value a block of that loop gives a parameter.
package P;
  function automatic int Limited(int n);
    begin : adding
      if (n > 2) disable adding;
      n = n + 100;
    end
    return n;
  endfunction

  int skipped = Limited(3);
  int added = Limited(1);
endpackage

class Holder;
  static int shared = P::Limited(2);
  int value;

  function new(int n);
    begin : filling
      value = n;
      if (n > 2) disable filling;
      value = value + 10;
    end
  endfunction
endclass

module Leaf #(
    parameter int N = 0
);
  int n = N;
endmodule

module Top;
  function automatic int Limited(int n);
    begin : outer
      begin : inner
        if (n == 9) disable outer;
        if (n > 2) disable inner;
        n = n + 100;
      end
      n = n + 1000;
    end
    return n;
  endfunction

  localparam int kSkipped = Limited(9);
  localparam int kAdded = Limited(1);

  for (genvar i = 0; i < Limited(5) - 1002; i++) begin : gen
    Leaf #(.N(Limited(i))) leaf ();
  end

  int from_initializer = Limited(4);
  Holder first = new(1);
  Holder second = new(5);

  wire [31:0] driven = Limited(2);

  int count = 0;
  for (genvar i = 0; i < Limited(5) - 1002; i++) begin : counted
    initial count++;
  end

  int from_process;
  initial from_process = Limited(3);

  int waited_for = 1;
  int waited_until = -1;
  initial begin
    wait (Limited(waited_for) == 1003);
    waited_until = $time;
  end
  initial #2 waited_for = 3;

  // What a call started inside the block ends with it.
  int started = 0;
  int outside = 0;
  function automatic void Starts();
    fork
      #5 outside++;
    join_none
    begin : starting
      fork
        #5 started++;
      join_none
      disable starting;
    end
  endfunction
  initial Starts();

  int from_final;
  final begin
    if (waited_until !== 2)
      $fatal(1, "the wait ended at %0d, expected 2", waited_until);
    if (started !== 0) $fatal(1, "started was %0d, expected 0", started);
    if (outside !== 1) $fatal(1, "outside was %0d, expected 1", outside);
    from_final = Limited(9);
    if (from_final !== 9)
      $fatal(1, "the final procedure's call gave %0d, expected 9", from_final);
    if (from_process !== 1003)
      $fatal(1, "a process's call gave %0d, expected 1003", from_process);
    if (P::skipped !== 3)
      $fatal(1, "P::skipped was %0d, expected 3", P::skipped);
    if (P::added !== 101)
      $fatal(1, "P::added was %0d, expected 101", P::added);
    if (Holder::shared !== 102)
      $fatal(1, "Holder::shared was %0d, expected 102", Holder::shared);
    if (kSkipped !== 9)
      $fatal(1, "kSkipped was %0d, expected 9", kSkipped);
    if (kAdded !== 1101)
      $fatal(1, "kAdded was %0d, expected 1101", kAdded);
    if (count !== 3)
      $fatal(1, "the loop built %0d blocks, expected 3", count);
    if (gen[0].leaf.n !== 1100)
      $fatal(1, "gen[0].leaf.n was %0d, expected 1100", gen[0].leaf.n);
    if (gen[2].leaf.n !== 1102)
      $fatal(1, "gen[2].leaf.n was %0d, expected 1102", gen[2].leaf.n);
    if (from_initializer !== 1004)
      $fatal(1, "from_initializer was %0d, expected 1004", from_initializer);
    if (first.value !== 11)
      $fatal(1, "first.value was %0d, expected 11", first.value);
    if (second.value !== 5)
      $fatal(1, "second.value was %0d, expected 5", second.value);
    if (driven !== 1102)
      $fatal(1, "driven was %0d, expected 1102", driven);
    $display("All checks passed");
  end
endmodule
