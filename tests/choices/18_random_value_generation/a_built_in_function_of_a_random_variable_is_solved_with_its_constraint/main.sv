// LRM 18.5.11 has a function called before the constraints reading its answer
// are solved, the random variables it is handed chosen first, and gives as its
// reason that a function's body may hold what a constraint cannot. It does not
// say whether a function the standard itself defines is one of these. Lyra
// reads it as being about functions a program declares: where the standard
// gives the value of a built-in function wholly by the value of its integral
// argument -- the bit vector functions (LRM 20.9), $clog2 (LRM 20.8.1), the
// methods of an enumeration but for name() (LRM 6.19.5) -- the function is an
// operator of the constraint. So a call finds a solution wherever there is one
// (LRM 18.3), whichever of the argument and the answer the constraint fixes,
// and no variable is chosen before another.
//
// Each constraint below has solutions few of its variables' values meet, so
// that a tool choosing the argument first fails nearly every call.
module Top;
  typedef bit [37:0] joined_t;
  typedef enum bit [5:0] {RED = 3, GREEN = 9, BLUE = 17, GRAY = 40, PINK = 41} color_t;
  typedef enum logic [1:0] {OFF = 2'b00, ON = 2'b01, LOST = 2'bxx} half_t;
  typedef enum bit [99:0] {NEAR = 100'h1, TOP = 100'h8_0000_0000_0000_0000_0000_0000} far_t;

  localparam int Calls = 40;

  class Masks;
    rand bit [31:0] v;
    rand bit [31:0] w;
    rand int n;
    rand bit [15:0] row[3];
    rand bit signed [31:0] s;
    bit [5:0] held = 6'b010000;

    constraint whole { $onehot(v); }
    constraint both_ways { n == $countones(w); n == 30; }
    constraint each { foreach (row[i]) $countones(row[i]) == i + 14; }
    constraint of_signed { $countones(s) == 31; s < 0; }
  endclass

  class Selected;
    rand bit [31:0] v;
    rand bit [31:0] w;
    rand bit [2:0] by;
    rand bit guard;

    constraint guarded {
      by == 3 -> $onehot(v);
      if (guard) $countones(w) == 32;
      else $countones(w) == 0;
    }
    constraint fixed { by == 3; }
    constraint wished { soft $onehot0(w); }
  endclass

  int found;
  int seen_bit[int];
  int seen_color[color_t];

  initial begin
    static Masks m = new;
    static Selected chosen = new;
    bit [31:0] v;
    bit [31:0] w;
    bit [31:0] state;
    bit [5:0] part;
    bit [255:0] wide;
    bit one;
    int n;
    int unsigned step;
    color_t p;
    color_t q;
    half_t half;
    far_t far;
    static int squares[33] = '{6: 36, default: 0};

    for (int i = 0; i < Calls; ++i) begin
      if (m.randomize() !== 1) $fatal(1, "a class counting bits failed");
      if ($countones(m.v) !== 1) $fatal(1, "$onehot chose %b", m.v);
      if ($countones(m.w) !== 30 || m.n !== 30)
        $fatal(1, "a count of 30 chose %b beside %0d", m.w, m.n);
      foreach (m.row[k])
        if ($countones(m.row[k]) !== k + 14)
          $fatal(1, "element %0d was %b", k, m.row[k]);
      if ($countones(m.s) !== 31 || !(m.s < 0))
        $fatal(1, "a signed variable was %b", m.s);

      if (chosen.randomize() !== 1) $fatal(1, "a guarded count failed");
      if ($countones(chosen.v) !== 1)
        $fatal(1, "$onehot under a guard chose %b", chosen.v);
      if (chosen.w !== (chosen.guard ? '1 : '0))
        $fatal(1, "a guard of %b chose %b", chosen.guard, chosen.w);
      if (chosen.guard !== 0)
        $fatal(1, "the soft $onehot0 was given up though it could be kept");

      if (std::randomize(v) with { $onehot0(v); v != 0; } !== 1)
        $fatal(1, "$onehot0 failed");
      if ($countones(v) !== 1) $fatal(1, "$onehot0 chose %b", v);

      if (std::randomize(v) with { $countbits(v, '0) == 3; } !== 1)
        $fatal(1, "a count of zeros failed");
      if ($countones(v) !== 29) $fatal(1, "a count of zeros chose %b", v);

      // A random variable holds no x or z, so only the ones are counted.
      if (std::randomize(v) with { $countbits(v, 'x, '1, 'z, '1) == 2; } !== 1)
        $fatal(1, "a count of ones and unknown bits failed");
      if ($countones(v) !== 2) $fatal(1, "that count chose %b", v);

      if (std::randomize(v, n) with { n == $countbits(v, '0, '1); } !== 1)
        $fatal(1, "a count of every bit failed");
      if (n !== 32) $fatal(1, "every bit of 32 counted as %0d", n);

      if (std::randomize(v, one) with { one == $isunknown(v); v == 5; } !== 1)
        $fatal(1, "$isunknown failed");
      if (one !== 0 || v !== 5) $fatal(1, "$isunknown of %b was %b", v, one);

      if (std::randomize(v) with { !$isunknown(v) -> v == 77; } !== 1)
        $fatal(1, "$isunknown as a guard failed");
      if (v !== 77) $fatal(1, "$isunknown as a guard chose %0d", v);

      state = 32'h1;
      if (std::randomize(part) with {
            $onehot(joined_t'({state, part}));
          } !== 1)
        $fatal(1, "a count over a held value failed");
      if (part !== 0) $fatal(1, "a held bit beside chose %b", part);

      if (std::randomize(v) with { $onehot(v & 32'hff00); (v & 32'hff) == 0; } !== 1)
        $fatal(1, "a masked count failed");
      if ($countones(v & 32'hff00) !== 1 || v[7:0] !== 0)
        $fatal(1, "a masked count chose %b", v);

      if (std::randomize(v) with { $countones(v[7:0]) == 8; $countones(v[31:8]) == 0; } !== 1)
        $fatal(1, "counts of parts failed");
      if (v !== 32'hff) $fatal(1, "counts of parts chose %h", v);

      if (std::randomize(v, w) with {
            $countones(v) + $countones(w) == 3;
            $countones(v) == 2;
            (v & w) == 0;
          } !== 1)
        $fatal(1, "two counts failed");
      if ($countones(v) !== 2 || $countones(w) !== 1 || (v & w) !== 0)
        $fatal(1, "two counts chose %b and %b", v, w);

      if (std::randomize(v) with { $countones(v) inside {1, [31:32]}; } !== 1)
        $fatal(1, "a count in a set failed");
      if ($countones(v) !== 1 && $countones(v) !== 31 && $countones(v) !== 32)
        $fatal(1, "a count in a set chose %b", v);

      if (std::randomize(wide) with { $countones(wide) == 3; } !== 1)
        $fatal(1, "a count of a wide variable failed");
      if ($countones(wide) !== 3) $fatal(1, "that count chose %h", wide);

      if (std::randomize(v) with { $clog2(v) == 3; } !== 1)
        $fatal(1, "$clog2 failed");
      if (!(v inside {[5:8]})) $fatal(1, "$clog2 of 3 chose %0d", v);
      if (std::randomize(v) with { $clog2(v) == 0; } !== 1)
        $fatal(1, "$clog2 of zero failed");
      if (!(v inside {0, 1})) $fatal(1, "$clog2 of 0 chose %0d", v);
      if (std::randomize(v) with { $clog2(v) == 32; } !== 1)
        $fatal(1, "$clog2 of the greatest failed");
      if (!(v > 32'h8000_0000)) $fatal(1, "$clog2 of 32 chose %h", v);

      if (std::randomize(p) with { p.next() == RED; } !== 1)
        $fatal(1, "next() failed");
      if (p !== PINK) $fatal(1, "next() to RED chose %s", p.name());
      if (std::randomize(p) with { p.prev(2) == PINK; } !== 1)
        $fatal(1, "prev(2) failed");
      if (p !== GREEN) $fatal(1, "prev(2) to PINK chose %s", p.name());
      if (std::randomize(p) with { p.next(0) == BLUE; p.prev(5) == BLUE; p.next(11) == GRAY; } !== 1)
        $fatal(1, "steps around the enumeration failed");
      if (p !== BLUE) $fatal(1, "those steps chose %s", p.name());
      if (std::randomize(p, q, step) with { q == p.next(step); p == GRAY; q == GREEN; step < 5; } !== 1)
        $fatal(1, "a random step failed");
      if (step !== 3) $fatal(1, "from GRAY to GREEN took %0d", step);

      if (std::randomize(p, step) with { p.prev(step) == RED; p == GRAY; step < 5; } !== 1)
        $fatal(1, "a random step back failed");
      if (step !== 3) $fatal(1, "back from GRAY to RED took %0d", step);

      // No random variable holds the member that is x, which is still a place
      // on the way round.
      if (std::randomize(half) with { half.next() == ON; } !== 1)
        $fatal(1, "a step beside an unknown member failed");
      if (half !== OFF) $fatal(1, "a step to ON began at %b", half);
      if (std::randomize(half) with { half.next(2) == OFF; half != OFF; } !== 1)
        $fatal(1, "a step past an unknown member failed");
      if (half !== ON) $fatal(1, "a step past it to OFF began at %b", half);

      if (std::randomize(far) with { far.next() == NEAR; } !== 1)
        $fatal(1, "a step through a wide enumeration failed");
      if (far !== TOP) $fatal(1, "a step to NEAR began at %h", far);

      // An answer stands wherever a value does.
      if (std::randomize(v) with { v < 256; squares[$countones(v)] == 36; } !== 1)
        $fatal(1, "a count choosing an element failed");
      if ($countones(v) !== 6) $fatal(1, "the element at 6 was read at %b", v);
      if (std::randomize(v, n) with { n == (v[0] ? $countones(v) : $clog2(v)); n == 32; } !== 1)
        $fatal(1, "a choice between two functions failed");
      if (n !== (v[0] ? $countones(v) : $clog2(v)))
        $fatal(1, "a choice between two functions gave %0d of %h", n, v);

      // What these answer reads nothing of the variable.
      if (std::randomize(p, q, n) with {
            n == p.num();
            q == p.last();
            p != p.first() -> n == 0;
          } !== 1)
        $fatal(1, "the constants of an enumeration failed");
      if (p !== RED || q !== PINK || n !== 5)
        $fatal(1, "those constants chose %s, %s and %0d", p.name(), q.name(), n);
    end

    // A value that is no member steps to the default of the type (LRM
    // 6.19.5.3, 6.19.5.4), which for this enumeration is 0.
    part = 5;
    p = color_t'(part);
    if (std::randomize(step, q) with { step < 3; q == GREEN; p.next(step) == 0; p.prev(step) == 0; } !== 1)
      $fatal(1, "a step from no member failed");

    // Every solution is as likely as another, so 1000 draws give each of 10
    // about 100 and each of 5 about 200.
    for (int i = 0; i < 1000; ++i) begin
      bit [9:0] t;
      if (std::randomize(t) with { $onehot(t); } !== 1)
        $fatal(1, "$onehot of ten bits failed");
      seen_bit[$clog2(t)]++;
      if (std::randomize(p, q) with { q == p.next(); } !== 1)
        $fatal(1, "next() of ten pairs failed");
      if (q !== p.next()) $fatal(1, "%s came after %s", q.name(), p.name());
      seen_color[p]++;
    end
    foreach (seen_bit[k])
      if (seen_bit[k] < 60 || seen_bit[k] > 140)
        $fatal(1, "bit %0d was chosen %0d times of 1000", k, seen_bit[k]);
    foreach (seen_color[k])
      if (seen_color[k] < 140 || seen_color[k] > 260)
        $fatal(1, "%s was chosen %0d times of 1000", k.name(), seen_color[k]);
    if (seen_bit.size() !== 10 || seen_color.size() !== 5)
      $fatal(1, "chose %0d bits and %0d colors", seen_bit.size(), seen_color.size());

    // Where there is no solution, the call fails.
    if (std::randomize(v) with { $countones(v) == 33; } !== 0)
      $fatal(1, "33 ones were found in 32 bits");
    if (std::randomize(v) with { $onehot(v); v == 3; } !== 0)
      $fatal(1, "3 was found to have one bit set");

    $display("All checks passed");
  end
endmodule
