// @reports: error count=7
//
// "Constraints support only 2-state values. The 4-state values (x or z) or
// 4-state operators ... are illegal and shall result in an error" (LRM 18.3).
// So a call whose constraint reads a variable holding an unknown bit is in
// error, wherever the constraint reads it: compared, ordered, computed with, a
// member of a set, the condition of an implication, a distribution's weight,
// or a bound of a range a distribution gives (LRM 18.5.3, 18.5.5). With every
// bit known, the same constraints are met.
module Top;
  class Compared;
    logic [1:0] held = 2;
    rand bit [1:0] x;
    constraint c { x == held; }
  endclass

  class Ordered;
    logic [1:0] held = 2;
    rand bit [1:0] x;
    constraint c { x < held; }
  endclass

  class Computed;
    logic [1:0] held = 2;
    rand bit [3:0] x;
    constraint c { x == held + 1; }
  endclass

  class Member;
    logic [1:0] held = 2;
    rand bit [1:0] x;
    constraint c { x inside {held, 1}; }
  endclass

  class Condition;
    logic held = 1;
    rand bit [1:0] x;
    constraint c { held -> x == 2; }
  endclass

  class Weight;
    logic [1:0] held = 2;
    rand bit [1:0] x;
    constraint c { x dist {1 := held, 2 := 1}; }
  endclass

  class Bound;
    logic [1:0] held = 2;
    rand bit [1:0] x;
    constraint c { x dist {[1 : held] := 1}; }
  endclass

  initial begin
    static Compared compared = new;
    static Ordered ordered = new;
    static Computed computed = new;
    static Member member = new;
    static Condition condition = new;
    static Weight weight = new;
    static Bound bound = new;

    if (compared.randomize() !== 1 || compared.x !== 2) $fatal(1, "compared: %0d", compared.x);
    if (ordered.randomize() !== 1 || ordered.x >= 2) $fatal(1, "ordered: %0d", ordered.x);
    if (computed.randomize() !== 1 || computed.x !== 3) $fatal(1, "computed: %0d", computed.x);
    if (member.randomize() !== 1 || !(member.x inside {1, 2})) $fatal(1, "member: %0d", member.x);
    if (condition.randomize() !== 1 || condition.x !== 2)
      $fatal(1, "condition: %0d", condition.x);
    if (weight.randomize() !== 1 || !(weight.x inside {1, 2})) $fatal(1, "weight: %0d", weight.x);
    if (bound.randomize() !== 1 || !(bound.x inside {1, 2})) $fatal(1, "bound: %0d", bound.x);

    compared.held = 2'b1x;
    ordered.held = 2'b1x;
    computed.held = 2'b1x;
    member.held = 2'b1x;
    condition.held = 1'bx;
    weight.held = 2'b1x;
    bound.held = 2'b1x;
    $display("Ready for the report");
    void'(compared.randomize());
    void'(ordered.randomize());
    void'(computed.randomize());
    void'(member.randomize());
    void'(condition.randomize());
    void'(weight.randomize());
    void'(bound.randomize());
    $display("All checks passed");
  end
endmodule
