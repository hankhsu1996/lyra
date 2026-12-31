// A call draws every combination of values its constraints allow equally
// often (LRM 18.5.9), however wide the variables a constraint relates. Each
// class below allows a small set of combinations of wide values that one
// constraint ties together -- a comparison, a sum, a chain of comparisons, a
// set of values that differ pairwise, a value equal to a sum of two others, a
// product of two, a chain with a sum over it -- and the draws are counted per
// part of that set, each part's count checked against its share of the set with
// a margin of about six standard deviations.
module Top;
  // y <= x with x in [1:2]: five pairs, (1,0) (1,1) (2,0) (2,1) (2,2).
  class Below;
    rand int x;
    rand int y;
    constraint c {
      x inside {[1 : 2]};
      y >= 0;
      y <= x;
    }
  endclass

  // a + b == 200 with each in [10:200]: a takes 10 to 190, 181 values, 90 of
  // them below 100.
  class Sum;
    rand bit [15:0] a;
    rand bit [15:0] b;
    constraint c {
      a inside {[10 : 200]};
      b inside {[10 : 200]};
      a + b == 200;
    }
  endclass

  // first < second < third, each below 8: 56 triples, 21 with first == 0.
  class Chain;
    rand int unsigned first;
    rand int unsigned second;
    rand int unsigned third;
    constraint c {
      third < 8;
      first < second;
      second < third;
    }
  endclass

  // Three values below 6 that differ pairwise and differ from a fourth below
  // 6: 6 * 5 * 4 * 3 = 360 combinations, 60 with pick[0] == 0.
  class Distinct;
    rand bit [31:0] pick[3];
    rand bit [31:0] other;
    constraint c {
      other < 6;
      foreach (pick[i]) {
        pick[i] < 6;
        pick[i] != other;
      }
      unique {pick};
    }
  endclass

  // address == base + index * 4 with index below 64: every base with every
  // index, so index is below 32 in half of them and base's top bit is set in
  // half.
  class Address;
    rand bit [31:0] base;
    rand bit [31:0] index;
    rand bit [31:0] address;
    constraint c {
      index < 64;
      address == base + index * 4;
    }
  endclass

  // width * height <= 16 with neither 0: 50 pairs, 16 with width == 1.
  class Area;
    rand bit [31:0] width;
    rand bit [31:0] height;
    constraint c {
      width > 0;
      height > 0;
      64'(width) * height <= 16;
    }
  endclass

  // least <= middle <= most adding up to 12: 19 triples, 7 with least == 0.
  class Shares;
    rand bit [31:0] least;
    rand bit [31:0] middle;
    rand bit [31:0] most;
    constraint c {
      least <= middle;
      middle <= most;
      40'(least) + middle + most == 12;
    }
  endclass

  // Counts within six standard deviations of n * part / whole.
  function automatic bit near(int count, int n, int part, int whole);
    real p = real'(part) / whole;
    real mean = n * p;
    real margin = 6.0 * $sqrt(n * p * (1.0 - p));
    return count >= mean - margin && count <= mean + margin;
  endfunction

  int calls;
  int failures;
  int pairs[5];
  int low_a;
  int first_zero;
  int pick_zero;
  int low_index;
  int high_base;
  int narrowest;
  int least_zero;

  initial begin
    Below below;
    Sum sum;
    Chain chain;
    Distinct distinct;
    Address address;
    Area area;
    Shares shares;
    below = new;
    sum = new;
    chain = new;
    distinct = new;
    address = new;
    area = new;
    shares = new;
    for (int n = 0; n < 2000; n++) begin
      calls += below.randomize();
      pairs[(below.x == 1 ? 0 : 2) + below.y]++;
      calls += sum.randomize();
      if (sum.a + sum.b != 200 || sum.a < 10 || sum.b < 10) failures++;
      if (sum.a < 100) low_a++;
      calls += chain.randomize();
      if (!(chain.first < chain.second && chain.second < chain.third && chain.third < 8))
        failures++;
      if (chain.first == 0) first_zero++;
      calls += distinct.randomize();
      if (distinct.pick[0] == distinct.pick[1] || distinct.pick[0] == distinct.pick[2]
          || distinct.pick[1] == distinct.pick[2])
        failures++;
      foreach (distinct.pick[i])
        if (distinct.pick[i] >= 6 || distinct.pick[i] == distinct.other) failures++;
      if (distinct.pick[0] == 0) pick_zero++;
      calls += address.randomize();
      if (address.index >= 64 || address.address != address.base + address.index * 4)
        failures++;
      if (address.index < 32) low_index++;
      if (address.base[31]) high_base++;
      calls += area.randomize();
      if (area.width == 0 || area.height == 0 || 64'(area.width) * area.height > 16)
        failures++;
      if (area.width == 1) narrowest++;
      calls += shares.randomize();
      if (!(shares.least <= shares.middle && shares.middle <= shares.most)
          || 40'(shares.least) + shares.middle + shares.most != 12)
        failures++;
      if (shares.least == 0) least_zero++;
    end
  end

  final begin
    if (calls !== 14000) $fatal(1, "%0d of 14000 calls succeeded", calls);
    if (failures !== 0) $fatal(1, "%0d draws broke their constraints", failures);
    foreach (pairs[i])
      if (!near(pairs[i], 2000, 1, 5)) $fatal(1, "the pairs below x were drawn %p", pairs);
    if (!near(low_a, 2000, 90, 181)) $fatal(1, "a < 100 was drawn %0d times in 2000", low_a);
    if (!near(first_zero, 2000, 21, 56))
      $fatal(1, "first == 0 was drawn %0d times in 2000", first_zero);
    if (!near(pick_zero, 2000, 60, 360))
      $fatal(1, "pick[0] == 0 was drawn %0d times in 2000", pick_zero);
    if (!near(low_index, 2000, 1, 2))
      $fatal(1, "index < 32 was drawn %0d times in 2000", low_index);
    if (!near(high_base, 2000, 1, 2))
      $fatal(1, "base[31] was drawn %0d times in 2000", high_base);
    if (!near(narrowest, 2000, 16, 50))
      $fatal(1, "width == 1 was drawn %0d times in 2000", narrowest);
    if (!near(least_zero, 2000, 7, 19))
      $fatal(1, "least == 0 was drawn %0d times in 2000", least_zero);
    $display("All checks passed");
  end
endmodule
