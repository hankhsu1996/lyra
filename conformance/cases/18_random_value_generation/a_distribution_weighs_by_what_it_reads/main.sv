// A weight of a distribution is any integral expression, and an item any value
// range (LRM 18.5.3), so both may read random variables of the same call, and
// so may the condition the distribution is under. Weights change how likely the
// legal answers are and never which they are, so what a weight reads is itself
// drawn as the constraints ask, and the distribution then weighs with the
// values drawn. The checks of how often allow what a standard's reader may
// derive either way; those of which value came out are exact.
module Top;
  localparam int kDraws = 1000;

  // Weight 0 excludes c where `allow` is 0.
  class Weight;
    typedef enum bit [1:0] {A, B, C} kind_e;
    rand kind_e kind;
    rand bit allow;
    constraint c {kind dist {A := 70, B := 30, C := (allow ? 900 : 0)};}
  endclass

  // `allow` weighed by a distribution of its own, stated after the one that
  // reads it.
  class WeighedAfter;
    rand bit [1:0] kind;
    rand bit allow;
    constraint k {kind dist {0 := 1, 1 := (allow ? 99 : 0)};}
    constraint a {allow dist {0 := 9, 1 := 1};}
  endclass

  class FixedByAConstraint;
    rand bit [1:0] kind;
    rand bit [7:0] w;
    constraint c {
      kind dist {0 := 1, 1 := w};
      w == 0;
    }
  endclass

  // The weight is `w` for the whole range, and the range ends where `top` says.
  class Bounds;
    rand bit [7:0] x;
    rand bit [3:0] low, top;
    constraint c {
      low < top;
      x dist {[low:top] :/ 1};
    }
  endclass

  class Default;
    rand bit [2:0] x;
    rand bit open;
    constraint c {x dist {1 := 1, default :/ (open ? 1 : 0)};}
  endclass

  // y is one value of 256 where p holds and any where it does not.
  class Conditioned;
    rand bit p;
    rand bit [7:0] y;
    constraint c {
      if (p) y dist {0 := 99, [1:255] :/ 1};
      else y dist {7 := 1, 9 := 1};
    }
  endclass

  // Conditions and weights that name the subject and are the same whatever it
  // is, by what they say or by another constraint: each distribution is asked
  // for at every answer, so 3 is nine times as likely as the rest together.
  class AlwaysTheSame;
    rand bit [1:0] by_sum, by_constraint, by_weight;
    rand bit [2:0] low;
    constraint h {by_constraint != 0;}
    constraint c {
      int'(by_sum) + int'(low) != 11 -> {by_sum dist {3 := 9, default :/ 1};}
      if (by_constraint == 0) by_constraint dist {1 := 1};
      else by_constraint dist {3 := 9, default :/ 1};
      by_weight dist {3 := (int'(by_weight) + int'(low) < 11 ? 9 : 1), default :/ 1};
    }
  endclass

  // In each pair the first distribution hangs on the subject of the second, x,
  // and x hangs on nothing of the first, so x keeps its weights: where c is
  // high it is low nine times in ten. How the text says so makes no difference:
  // by a condition on x, on a flag or a copy tied to x by a constraint, by a
  // condition naming y that y does not change, or by a weight that is a copy.
  class Chained;
    rand bit [2:0] x, y, c;
    constraint k {
      x > 3 -> y dist {[0:3] :/ 1, [4:7] :/ 9};
      c > 3 -> x dist {[0:3] :/ 9, [4:7] :/ 1};
    }
  endclass
  class ChainedByAFlag;
    rand bit [2:0] x, y, c;
    rand bit high;
    constraint k {
      high == (x > 3);
      high -> y dist {[0:3] :/ 1, [4:7] :/ 9};
      c > 3 -> x dist {[0:3] :/ 9, [4:7] :/ 1};
    }
  endclass
  class ChainedByACopy;
    rand bit [2:0] x, y, c, copy;
    constraint k {
      copy == x;
      copy > 3 -> y dist {[0:3] :/ 1, [4:7] :/ 9};
      c > 3 -> x dist {[0:3] :/ 9, [4:7] :/ 1};
    }
  endclass
  class ChainedNamingBoth;
    rand bit [2:0] x, y, c;
    constraint k {
      x > 3 -> y dist {[0:3] :/ 1, [4:7] :/ 9};
      3'((y + c) - y) > 3 -> x dist {[0:3] :/ 9, [4:7] :/ 1};
    }
  endclass
  // No one bit of the weight says which item x is in.
  class ChainedByAWeight;
    rand bit [2:0] x, y, c, copy;
    constraint k {
      copy == x;
      y dist {[0:3] :/ copy, [4:7] :/ 1};
      c > 3 -> x dist {[0:2] :/ 9, [3:5] :/ 1};
    }
  endclass

  // A weight of many values, whose low bits are the copy.
  class ChainedByAWideWeight;
    rand bit [2:0] x, y, c;
    rand bit [15:0] w;
    constraint k {
      w[2:0] == x;
      y dist {[0:3] :/ w, [4:7] :/ 1};
      c > 3 -> x dist {[0:3] :/ 9, [4:7] :/ 1};
    }
  endclass

  // Each weight reads the other's subject, so neither can be weighed first.
  class Circle;
    rand bit [1:0] x, y;
    constraint c {
      x dist {1 := y, 2 := 1};
      y dist {1 := x, 3 := 1};
    }
  endclass

  // A weight reading the very value it weighs: 0 weighs nothing.
  class Own;
    rand bit [2:0] x;
    constraint c {x dist {[0:7] := x};}
  endclass

  // The weight is never zero, so no value of w is excluded.
  class NeverZero;
    rand bit x;
    rand bit [3:0] w;
    constraint c {x dist {0 := {w, 1'b1}, 1 := 1};}
  endclass

  class Soft;
    rand bit [3:0] x;
    rand bit on;
    constraint c {soft x dist {3 := on, 4 := 1};}
    constraint o {on == 0;}
  endclass

  class Elements;
    rand bit [3:0] a[3];
    rand bit [3:0] q[];
    rand bit [2:0] limit;
    constraint c {
      q.size() inside {[1:3]};
      limit > 0;
      foreach (a[i]) a[i] dist {[0:limit] := 1, 15 := 0};
      foreach (q[i]) q[i] dist {limit := 1, 8 := limit};
    }
  endclass

  class Leaf;
    rand bit [3:0] w;
  endclass
  class Holder;
    rand Leaf leaf;
    rand bit x;
    constraint c {x dist {0 := 1, 1 := leaf.w};}
    function new;
      leaf = new;
    endfunction
  endclass

  function automatic void near(string what, int seen, int low, int high);
    if (seen < low || seen > high)
      $fatal(1, "%s came %0d times in %0d, outside [%0d:%0d]", what, seen, kDraws,
          low, high);
  endfunction

  // How often x was high of the draws where c was, one in ten by the weights.
  function automatic void keeps_weights(string what, int high, int asked);
    if (asked < 300 || high * 100 < asked * 3 || high * 100 > asked * 22)
      $fatal(1, "%s: x was high %0d times of %0d", what, high, asked);
  endfunction

  initial begin
    Chained chained;
    ChainedByAFlag by_flag;
    ChainedByACopy by_copy;
    ChainedNamingBoth naming_both;
    ChainedByAWeight by_weight;
    ChainedByAWideWeight by_wide;
    int asked[6];
    int high[6];
    Weight weight;
    WeighedAfter weighed_after;
    FixedByAConstraint fixed;
    Bounds bounds;
    Default by_default;
    Conditioned conditioned;
    AlwaysTheSame same;
    Circle circle;
    Own own;
    NeverZero never_zero;
    Soft soft_one;
    Elements elements;
    Holder holder;
    bit [1:0] kind;
    bit allow;
    int allowed, chosen, allowed_c, forbidden_a, forbidden;
    int threes[3];
    chained = new;
    by_flag = new;
    by_copy = new;
    naming_both = new;
    by_weight = new;
    by_wide = new;
    weight = new;
    weighed_after = new;
    fixed = new;
    bounds = new;
    by_default = new;
    conditioned = new;
    same = new;
    circle = new;
    own = new;
    never_zero = new;
    soft_one = new;
    elements = new;
    holder = new;

    allowed = 0;
    allowed_c = 0;
    forbidden = 0;
    forbidden_a = 0;
    for (int n = 0; n < kDraws; n++) begin
      if (weight.randomize() !== 1) $fatal(1, "the weight call failed");
      if (weight.allow) begin
        allowed++;
        allowed_c += int'(weight.kind == Weight::C);
      end else begin
        forbidden++;
        forbidden_a += int'(weight.kind == Weight::A);
        if (weight.kind == Weight::C) $fatal(1, "a value of weight zero came out");
      end
    end
    // Three of the five legal pairs hold `allow`, which no weight speaks of.
    near("allow", allowed, 400, 700);
    // 900 in 1000 where it is allowed, 70 in 100 for A where it is not.
    if (allowed_c * 100 < allowed * 80) $fatal(1, "C %0d of %0d", allowed_c, allowed);
    if (forbidden_a * 100 < forbidden * 55 || forbidden_a * 100 > forbidden * 85)
      $fatal(1, "A %0d of %0d", forbidden_a, forbidden);

    // Held by its mode, a weight's variable is the value it holds.
    weight.allow.rand_mode(0);
    weight.allow = 0;
    repeat (50) begin
      if (weight.randomize() !== 1) $fatal(1, "the held call failed");
      if (weight.kind == Weight::C) $fatal(1, "a held weight of zero was drawn");
    end

    allowed = 0;
    chosen = 0;
    for (int n = 0; n < kDraws; n++) begin
      if (weighed_after.randomize() !== 1) $fatal(1, "the weighed call failed");
      if (weighed_after.kind > 1) $fatal(1, "kind was %0d", weighed_after.kind);
      if (!weighed_after.allow && weighed_after.kind == 1)
        $fatal(1, "a value of weight zero came out");
      allowed += int'(weighed_after.allow);
      chosen += int'(weighed_after.kind == 1);
    end
    near("a weighed allow", allowed, 50, 160);
    near("its kind", chosen, 45, 160);

    // Ordered, `allow` is drawn on its own.
    allowed = 0;
    for (int n = 0; n < kDraws; n++) begin
      if (std::randomize(kind, allow) with {
            kind dist {0 := 1, 1 := (allow ? 1 : 0), 2 := (allow ? 1 : 0)};
            solve allow before kind;
          } !== 1)
        $fatal(1, "the ordered call failed");
      if (!allow && kind !== 0) $fatal(1, "a value of weight zero came out");
      allowed += int'(allow);
    end
    near("an ordered allow", allowed, 400, 600);

    chosen = 0;
    for (int n = 0; n < kDraws; n++) begin
      if (fixed.randomize() !== 1) $fatal(1, "the fixed call failed");
      if (fixed.kind !== 0) $fatal(1, "a weight fixed at zero was drawn");

      if (bounds.randomize() !== 1) $fatal(1, "the bounded call failed");
      if (bounds.x < 8'(bounds.low) || bounds.x > 8'(bounds.top))
        $fatal(1, "%0d outside [%0d:%0d]", bounds.x, bounds.low, bounds.top);

      if (by_default.randomize() !== 1) $fatal(1, "the default call failed");
      if (!by_default.open && by_default.x !== 1)
        $fatal(1, "a default of weight zero gave %0d", by_default.x);

      if (circle.randomize() !== 1) $fatal(1, "the circular call failed");
      if (!((circle.x == 1 && circle.y != 0) || circle.x == 2))
        $fatal(1, "circle: x %0d y %0d", circle.x, circle.y);
      if (!((circle.y == 1 && circle.x != 0) || circle.y == 3))
        $fatal(1, "circle: x %0d y %0d", circle.x, circle.y);

      if (own.randomize() !== 1) $fatal(1, "the own-weight call failed");
      if (own.x === 0) $fatal(1, "own: x was 0");

      if (never_zero.randomize() !== 1) $fatal(1, "the never-zero call failed");
      chosen += int'(never_zero.x);
    end
    // At most an even chance, where w is 0.
    near("a weight of one", chosen, 1, 550);

    allowed = 0;
    chosen = 0;
    for (int n = 0; n < kDraws; n++) begin
      if (conditioned.randomize() !== 1) $fatal(1, "the conditioned call failed");
      if (conditioned.p) begin
        allowed++;
        chosen += int'(conditioned.y == 0);
      end else if (!(conditioned.y inside {7, 9}))
        $fatal(1, "conditioned: y was %0d", conditioned.y);
    end
    // 256 of the 258 legal pairs hold p, whatever the weights are.
    near("p", allowed, 400, kDraws);
    if (chosen * 100 < allowed * 90) $fatal(1, "y was 0 %0d of %0d", chosen, allowed);

    threes = '{default: 0};
    for (int n = 0; n < kDraws; n++) begin
      if (same.randomize() !== 1) $fatal(1, "the always-asked call failed");
      threes[0] += int'(same.by_sum == 3);
      threes[1] += int'(same.by_constraint == 3);
      threes[2] += int'(same.by_weight == 3);
    end
    near("3 under a sum", threes[0], 840, 950);
    near("3 under a constrained condition", threes[1], 840, 950);
    near("3 by a weight of one value", threes[2], 840, 950);

    asked = '{default: 0};
    high = '{default: 0};
    for (int n = 0; n < kDraws; n++) begin
      if (chained.randomize() !== 1 || by_flag.randomize() !== 1 ||
          by_copy.randomize() !== 1 || naming_both.randomize() !== 1 ||
          by_weight.randomize() !== 1 || by_wide.randomize() !== 1)
        $fatal(1, "a chained call failed");
      if (chained.c > 3) begin
        asked[0]++;
        high[0] += int'(chained.x > 3);
      end
      if (by_flag.c > 3) begin
        asked[1]++;
        high[1] += int'(by_flag.x > 3);
      end
      if (by_copy.c > 3) begin
        asked[2]++;
        high[2] += int'(by_copy.x > 3);
      end
      if (naming_both.c > 3) begin
        asked[3]++;
        high[3] += int'(naming_both.x > 3);
      end
      if (by_weight.c > 3) begin
        asked[4]++;
        high[4] += int'(by_weight.x > 2);
      end
      if (by_wide.c > 3) begin
        asked[5]++;
        high[5] += int'(by_wide.x > 3);
      end
    end
    keeps_weights("chained", high[0], asked[0]);
    keeps_weights("chained by a flag", high[1], asked[1]);
    keeps_weights("chained by a copy", high[2], asked[2]);
    keeps_weights("chained naming both", high[3], asked[3]);
    keeps_weights("chained by a weight", high[4], asked[4]);
    keeps_weights("chained by a wide weight", high[5], asked[5]);

    repeat (100) begin
      if (soft_one.randomize() !== 1) $fatal(1, "the soft call failed");
      if (soft_one.x !== 4) $fatal(1, "soft: x was %0d", soft_one.x);

      if (elements.randomize() !== 1) $fatal(1, "the element call failed");
      foreach (elements.a[i])
        if (elements.a[i] > 4'(elements.limit))
          $fatal(1, "a[%0d] was %0d above %0d", i, elements.a[i], elements.limit);
      foreach (elements.q[i])
        if (elements.q[i] !== 4'(elements.limit) && elements.q[i] !== 8)
          $fatal(1, "q[%0d] was %0d, limit %0d", i, elements.q[i], elements.limit);

      if (holder.randomize() !== 1) $fatal(1, "the held object's call failed");
      if (holder.leaf.w == 0 && holder.x) $fatal(1, "a weight of zero was drawn");
    end
    $display("All checks passed");
  end
endmodule
