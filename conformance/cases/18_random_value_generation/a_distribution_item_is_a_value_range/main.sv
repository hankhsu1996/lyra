// An item of a distribution is a value range (LRM 18.5.3), the same one a set
// membership takes (LRM 11.4.13): a bound written $ is the lowest or the
// highest value of the type of the expression on the left, and a tolerance is
// the plain range it defines, its bounds swapped where they come out the other
// way round. Under := a range weighs as many values as it holds, so one
// reaching to $ weighs the values of the left expression's own type. A
// tolerance range in a set membership holds the same way, its center decided
// with the rest of the problem where it is a random variable.
module Top;
  class Ranges;
    rand bit [7:0] up;
    rand bit [7:0] down;
    rand byte signed_down;
    rand bit [7:0] near_absolute;
    rand bit [7:0] near_relative;
    rand bit [7:0] counted;
    rand bit [7:0] member_absolute;
    rand bit [7:0] member_relative;
    rand bit [7:0] center;
    rand bit [7:0] follows;
    rand bit [7:0] swapped;

    constraint drawn {
      up dist {[200:$] :/ 1};
      down dist {[$:3] := 1};
      signed_down dist {[$:-100] := 1};
      near_absolute dist {[100 +/- 5] := 1};
      near_relative dist {[100 +%- 10] :/ 1};
      // 255 values of weight 1 beside one of weight 255: 0 is half the draws.
      counted dist {[1:$] := 1, 0 := 255};
    }
    constraint members {
      member_absolute inside {[50 +/- 2]};
      member_relative inside {[50 +%- 10]};
      center inside {[10:200]};
      follows inside {[center +/- 3]};
      // A tolerance of -3 in an unsigned center's type comes out reversed.
      swapped inside {[center +/- -3]};
    }
  endclass

  int calls;
  int violations;
  int counted_zero;

  initial begin
    Ranges r;
    r = new;
    calls = 0;
    violations = 0;
    counted_zero = 0;
    for (int n = 0; n < 600; n++) begin
      calls += r.randomize();
      if (r.up < 200) violations++;
      if (r.down > 3) violations++;
      if (r.signed_down > -100) violations++;
      if (r.near_absolute < 95 || r.near_absolute > 105) violations++;
      if (r.near_relative < 90 || r.near_relative > 110) violations++;
      if (r.member_absolute < 48 || r.member_absolute > 52) violations++;
      if (r.member_relative < 45 || r.member_relative > 55) violations++;
      if (r.follows + 3 < r.center || r.follows > r.center + 3) violations++;
      if (r.swapped + 3 < r.center || r.swapped > r.center + 3) violations++;
      if (r.counted == 0) counted_zero++;
    end
  end

  final begin
    if (calls !== 600) $fatal(1, "%0d of 600 calls succeeded", calls);
    if (violations !== 0) $fatal(1, "%0d draws fell outside their range", violations);
    if (counted_zero < 220 || counted_zero > 380)
      $fatal(1, "0 was drawn %0d times in 600", counted_zero);
    $display("All checks passed");
  end
endmodule
