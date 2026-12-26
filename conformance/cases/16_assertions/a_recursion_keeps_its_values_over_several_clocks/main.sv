// A property whose operands begin at different clocks sets its local variables
// for each operand at the first tick of that operand's own clock (LRM 16.13.7),
// and an instance of the property inside itself does so again, with what its
// arguments are worth there (LRM 16.12.17). So a value handed on from one entry
// to the next is that of the operand it was handed on from, whatever has
// changed since, and a variable initialized where it is declared is so anew at
// every entry.
module Top;
  bit k0, k1, go, go_on;
  // The number of the step, one that jumps at step 4, and one that changes at
  // step 5 alone.
  int step, jumping, held;

  property SameAtOne(local input int x);
    (@(posedge k0) held == x) and (@(posedge k1) 1)
      and (@(posedge k0) go_on |=> SameAtOne(x));
  endproperty

  property SameAtOther(local input int x);
    (@(posedge k0) 1) and (@(posedge k1) held == x)
      and (@(posedge k0) go_on |=> SameAtOther(x));
  endproperty

  property Rising(local input int x, int of);
    (@(posedge k0) of == x) and (@(posedge k1) of >= x)
      and (@(posedge k0) go_on |=> Rising(x + 1, of));
  endproperty

  property Anew(int of);
    int y = of;
    (@(posedge k0) of == y) and (@(posedge k1) 1 ##1 of == y + 2)
      and (@(posedge k0) go_on |=> Anew(of));
  endproperty

  property FromEither(local input int x);
    (@(posedge k0) step == x) and (@(posedge k1) step >= x)
      and (@(posedge k0) go_on && step[0] |=> FromEither(x + 1))
      and (@(posedge k0) go_on && !step[0] |=> FromEither(x + 1));
  endproperty

  string told[6];
  assert property (@(posedge k0) go |-> SameAtOne(held))
    Tell(0, "pass"); else Tell(0, "fail");
  assert property (@(posedge k0) go |-> SameAtOther(held))
    Tell(1, "pass"); else Tell(1, "fail");
  assert property (@(posedge k0) go |-> Rising(step, step))
    Tell(2, "pass"); else Tell(2, "fail");
  assert property (@(posedge k0) go |-> Rising(jumping, jumping))
    Tell(3, "pass"); else Tell(3, "fail");
  assert property (@(posedge k0) go |-> Anew(step))
    Tell(4, "pass"); else Tell(4, "fail");
  assert property (@(posedge k0) go |-> FromEither(step))
    Tell(5, "pass"); else Tell(5, "fail");

  function automatic void Tell(int which, string outcome);
    told[which] = {told[which], $sformatf("%s at %0d;", outcome, step)};
  endfunction

  function automatic void Expect(int which, string what, string expected);
    if (told[which] != expected) begin
      $fatal(1, "%s: told '%s', expected '%s'", what, told[which], expected);
    end
  endfunction

  // The one attempt that evaluates anything begins at step 0, and the last
  // entry is at step 6, whose operand at `k1` begins at step 7.
  initial begin
    $assertvacuousoff(0);
    for (step = 0; step < 10; step++) begin
      go = step == 0;
      go_on = step < 6;
      jumping = step < 4 ? step : step + 1;
      held = step == 5 ? 8 : 7;
      #1 k0 = 1;
      k1 = step % 2 == 1;
      #1 k0 = 0;
      k1 = 0;
      #1;
    end
    Expect(0, "one value at every entry", "fail at 5;");
    Expect(1, "one value at the other clock", "fail at 5;");
    Expect(2, "one more at each entry", "pass at 7;");
    Expect(3, "one more at each entry of what jumps", "fail at 4;");
    Expect(4, "set anew at each entry", "pass at 9;");
    Expect(5, "entered from either of two places", "pass at 7;");
    $display("All checks passed");
    $finish(0);
  end
endmodule
