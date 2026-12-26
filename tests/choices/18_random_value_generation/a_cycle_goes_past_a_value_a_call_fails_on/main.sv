// A `randc` variable a function is handed is chosen before the constraint that
// reads the function's result, and may be given a value that constraint cannot
// be met at, which fails the call (LRM 18.4.2, 18.5.11). The standard does not
// say whether the variable's cycle has then given that value. Lyra counts it as
// given, so the next call goes on to another value: a cycle iterates over every
// value (LRM 18.4.2), and one that offered a value again until a call succeeded
// would fail every call from then on. Here 0 to 3 can be met and 4 to 7 cannot,
// so each run through the eight values answers once at each of 0 to 3.
module Top;
  function automatic int twice(bit [2:0] value);
    return 2 * value;
  endfunction

  class Limited;
    randc bit [2:0] turn;
    rand bit [2:0] low;
    constraint c { twice(turn) < (6 | low); }
  endclass

  initial begin
    for (int n = 0; n < 20; n++) begin
      automatic Limited l = new;
      l.srandom(n);
      repeat (3) begin
        automatic int answered[8] = '{default: 0};
        repeat (8) if (l.randomize() == 1) answered[l.turn]++;
        foreach (answered[value])
          if (answered[value] != (value < 4))
            $fatal(1, "object %0d answered %p", n, answered);
      end
    end
    $display("All checks passed");
  end
endmodule
