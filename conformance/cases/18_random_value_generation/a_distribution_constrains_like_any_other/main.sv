// A distribution is a constraint on which values are legal beside a rule of how
// likely each is: a value in none of its items, or of weight zero in all of
// them, is excluded "as a constraint" (LRM 18.5.3). So everything that reads the
// constraints of a call reads it with them. Two distributions tied together
// leave the values both allow, and a call having such a value succeeds; a soft
// constraint that can hold beside one is kept, and a soft distribution gives way
// only where nothing else would do (LRM 18.5.13); the size of an array is
// bounded by its distribution (LRM 18.4).
module Top;
  class Tied;
    rand bit [3:0] x, y;
    constraint c {
      x dist {1 := 1, 2 := 1};
      y dist {2 := 1, 3 := 1};
      x == y;
    }
  endclass

  // 3 is in an item of weight zero alone; 5 is in one of weight zero and in
  // another that weighs it.
  class ZeroWeight;
    rand bit [3:0] x;
    constraint c {x dist {3 := 0, 5 := 0, [4:6] :/ 3, 9 := 1};}
  endclass

  class SoftBeside;
    rand bit [3:0] x;
    constraint d {x dist {1 := 1, 2 := 1};}
    constraint s {soft x == 1;}
  endclass

  // The later soft constraint is kept, and the distribution beside it is too.
  class SoftDistribution;
    rand bit [7:0] x;
    constraint c {
      soft x dist {1 := 1, 2 := 1};
      soft x != 2;
    }
  endclass

  class SoftOutranked;
    rand bit [7:0] x;
    constraint c {
      soft x dist {1 := 1, 2 := 1};
      x > 9;
    }
  endclass

  class SoftDisabled;
    rand bit [7:0] x;
    constraint c {
      soft x dist {1 := 1};
      disable soft x;
    }
  endclass

  // Each distribution names every value, by a default or by its ranges, so what
  // it asks of an answer is always met and only its weights say anything. Where
  // `off` is 1 it is disabled and they say nothing (LRM 18.5.13.2).
  class SoftDisabledWhere;
    rand bit off;
    rand bit [2:0] x, y;
    constraint c {
      soft x dist {5 := 99, default :/ 1};
      soft y dist {[0:3] := 1, [4:7] := 99};
      if (off) {
        disable soft x;
        disable soft y;
      }
    }
  endclass

  // No value of y answers p == 1, so p is 0.
  class Guarded;
    rand bit p;
    rand bit [3:0] y;
    constraint c {
      p -> y dist {3 := 1};
      y != 3;
    }
  endclass

  // The distribution allows no value at all, so its condition is false.
  class NothingAllowed;
    rand bit p;
    rand bit [3:0] y;
    constraint c {p -> y dist {3 := 0};}
  endclass

  class Sized;
    rand bit [7:0] q[$];
    constraint c {
      q.size() dist {[4:8] := 1};
      q[3] == 7;
    }
  endclass

  // Every value of the cycle the distribution allows comes once in each four
  // calls (LRM 18.4.2).
  class Cyclic;
    randc bit [3:0] x;
    rand bit [3:0] y;
    constraint c {
      y dist {[4:7] := 1};
      x == y;
    }
  endclass

  int sizes_seen;

  initial begin
    Tied tied;
    ZeroWeight zero_weight;
    SoftBeside soft_beside;
    SoftDistribution soft_distribution;
    SoftOutranked soft_outranked;
    SoftDisabled soft_disabled;
    SoftDisabledWhere disabled_where;
    Guarded guarded;
    NothingAllowed nothing_allowed;
    Sized sized;
    Cyclic cyclic;
    int ones, highs;
    bit [15:0] seen;
    bit [8:0] sizes;
    tied = new;
    zero_weight = new;
    soft_beside = new;
    soft_distribution = new;
    soft_outranked = new;
    soft_disabled = new;
    disabled_where = new;
    guarded = new;
    nothing_allowed = new;
    sized = new;
    cyclic = new;
    ones = 0;
    seen = '0;
    sizes = '0;
    for (int n = 0; n < 200; n++) begin
      if (tied.randomize() !== 1) $fatal(1, "the tied call failed");
      if (tied.x !== 2 || tied.y !== 2)
        $fatal(1, "tied: x was %0d and y %0d", tied.x, tied.y);

      if (zero_weight.randomize() !== 1) $fatal(1, "the weight-zero call failed");
      if (!(zero_weight.x inside {4, 5, 6, 9}))
        $fatal(1, "zero weight: x was %0d", zero_weight.x);
      seen[zero_weight.x] = 1;

      if (soft_beside.randomize() !== 1) $fatal(1, "the soft call failed");
      if (soft_beside.x !== 1) $fatal(1, "soft beside: x was %0d", soft_beside.x);

      if (soft_distribution.randomize() !== 1) $fatal(1, "the soft dist failed");
      if (soft_distribution.x !== 1)
        $fatal(1, "soft distribution: x was %0d", soft_distribution.x);

      if (soft_outranked.randomize() !== 1) $fatal(1, "the outranked call failed");
      if (soft_outranked.x <= 9) $fatal(1, "outranked: x was %0d", soft_outranked.x);

      if (soft_disabled.randomize() !== 1) $fatal(1, "the disabled call failed");
      ones += int'(soft_disabled.x == 1);

      if (guarded.randomize() !== 1) $fatal(1, "the guarded call failed");
      if (guarded.p !== 0) $fatal(1, "guarded: p was 1");

      if (nothing_allowed.randomize() !== 1) $fatal(1, "nothing allowed: failed");
      if (nothing_allowed.p !== 0) $fatal(1, "nothing allowed: p was 1");
    end
    if (seen !== 16'b0000_0010_0111_0000) $fatal(1, "values seen: %b", seen);
    // One value of 256 where nothing prefers it.
    if (ones > 20) $fatal(1, "a disabled distribution chose x %0d times", ones);

    // Uniform where they are disabled: x is 5 in one of eight, y above 3 in half.
    for (int off = 0; off < 2; off++) begin
      ones = 0;
      highs = 0;
      for (int n = 0; n < 1000; n++) begin
        if (disabled_where.randomize() with {off == local::off;} !== 1)
          $fatal(1, "the call with a disable failed");
        ones += int'(disabled_where.x == 5);
        highs += int'(disabled_where.y > 3);
      end
      if (off == 0 && (ones < 950 || highs < 950))
        $fatal(1, "in force: 5 came %0d times and above 3 %0d", ones, highs);
      if (off == 1 && (ones > 200 || highs < 400 || highs > 600))
        $fatal(1, "disabled: 5 came %0d times and above 3 %0d", ones, highs);
    end

    for (int n = 0; n < 100; n++) begin
      if (sized.randomize() !== 1) $fatal(1, "the sized call failed");
      if (sized.q.size() < 4 || sized.q.size() > 8)
        $fatal(1, "the size was %0d", sized.q.size());
      if (sized.q[3] !== 7) $fatal(1, "q[3] was %0d", sized.q[3]);
      sizes[sized.q.size()] = 1;
    end
    if (sizes !== 9'b1_1111_0000) $fatal(1, "sizes seen: %b", sizes);

    for (int round = 0; round < 10; round++) begin
      seen = '0;
      for (int n = 0; n < 4; n++) begin
        if (cyclic.randomize() !== 1) $fatal(1, "the cyclic call failed");
        seen[cyclic.x] = 1;
      end
      if (seen !== 16'h00f0) $fatal(1, "round %0d saw %b", round, seen);
    end
    $display("All checks passed");
  end
endmodule
