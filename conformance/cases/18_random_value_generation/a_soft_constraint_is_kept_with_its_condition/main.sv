// A soft constraint is discarded only where no answer meets it together with
// the hard constraints and the soft ones of higher priority (LRM 18.5.13,
// 18.5.13.1). One under a condition holds wherever its condition does not, so
// where its expression cannot hold and its condition is free, the answers that
// keep it are those with the condition false. One under no condition that
// cannot hold is discarded, and the call succeeds.
module Top;
  class Implied;
    rand bit [3:0] a;
    constraint c {(a > 3) -> {soft 1'b0;}}
  endclass

  class Branches;
    rand bit [3:0] a;
    rand bit b;
    constraint c {
      if (b) {soft a == 9;}
      else {soft 1'b0;}
    }
  endclass

  // a[7:4] is 0, so the inner expression cannot hold.
  class Nested;
    rand bit [7:0] a;
    rand bit p, q;
    constraint h {a < 16;}
    constraint c {p -> {q -> {soft a > 20;}}}
    constraint p_holds {p;}
  endclass

  class InsideAnArray;
    rand bit v[4];
    constraint c {foreach (v[i]) v[i] -> {soft 1'b0;}}
  endclass

  class Unconditional;
    rand bit [3:0] a;
    constraint c {
      soft 1'b0;
      soft a == 5;
    }
  endclass

  // The condition holds, so nothing keeps the soft constraint.
  class ConditionHolds;
    rand bit [3:0] a;
    constraint c {
      a > 3;
      (a > 3) -> {soft 1'b0;}
      soft a == 6;
    }
  endclass

  initial begin
    Implied implied;
    Branches branches;
    Nested nested;
    InsideAnArray inside_an_array;
    Unconditional unconditional;
    ConditionHolds condition_holds;
    implied = new;
    branches = new;
    nested = new;
    inside_an_array = new;
    unconditional = new;
    condition_holds = new;
    repeat (100) begin
      if (implied.randomize() !== 1) $fatal(1, "the implied call failed");
      if (implied.a > 3) $fatal(1, "implied: a was %0d", implied.a);
      if (branches.randomize() !== 1) $fatal(1, "the branching call failed");
      if (branches.b !== 1 || branches.a !== 9)
        $fatal(1, "branches: b was %0d and a %0d", branches.b, branches.a);
      if (nested.randomize() !== 1) $fatal(1, "the nested call failed");
      if (nested.q !== 0) $fatal(1, "nested: q was 1");
      if (inside_an_array.randomize() !== 1) $fatal(1, "the array call failed");
      foreach (inside_an_array.v[i])
        if (inside_an_array.v[i] !== 0) $fatal(1, "v[%0d] was 1", i);
      if (unconditional.randomize() !== 1) $fatal(1, "a soft one failed the call");
      if (unconditional.a !== 5) $fatal(1, "a was %0d", unconditional.a);
      if (condition_holds.randomize() !== 1) $fatal(1, "a soft one failed it");
      if (condition_holds.a !== 6) $fatal(1, "a was %0d", condition_holds.a);
    end
    $display("All checks passed");
  end
endmodule
