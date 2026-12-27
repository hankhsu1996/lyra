// LRM 18.3 has a call find a solution wherever its constraints have one, at
// any width of the variables, and LRM 20.9 gives a count of bits at any width.
// It does not say whether a count of a random variable's bits is solved with
// its constraint; Lyra solves it so.
//
// A constraint may read a vector whole, by its bits, by parts that lie apart or
// overlap, or by the bits a mask leaves, and more than one of these at once.
// Each is asked here at widths below, at and past the 64 bits of a machine
// word and of several.
module Counts #(int W = 8);
  localparam int Half = (W + 1) / 2;

  task automatic check();
    bit [W-1:0] v;
    bit [W-1:0] w;
    bit [W-1:0] mask;
    bit got;
    for (int i = 0; i < W; ++i) mask[i] = i % 3 == 0;

    for (int i = 0; i < 3; ++i) begin
      got = std::randomize(v) with { $onehot(v); };
      if (!got || $countones(v) !== 1) $fatal(1, "%0d bits: one of them chose %h", W, v);

      got = std::randomize(v) with { $countones(v) == Half; };
      if (!got || $countones(v) !== Half) $fatal(1, "%0d bits: half of them chose %h", W, v);

      got = std::randomize(v) with { $countbits(v, '0) == 1; };
      if (!got || $countones(v) !== W - 1) $fatal(1, "%0d bits: all but one chose %h", W, v);

      got = std::randomize(v) with { $onehot0(v); v != 0; };
      if (!got || $countones(v) !== 1) $fatal(1, "%0d bits: read whole too chose %h", W, v);

      got = std::randomize(v) with { $onehot(v & mask); };
      if (!got || $countones(v & mask) !== 1) $fatal(1, "%0d bits: under a mask chose %h", W, v);

      got = std::randomize(v) with { $countones(v) inside {[1:2]}; v[0] == 1; };
      if (!got || !($countones(v) inside {1, 2}) || v[0] !== 1)
        $fatal(1, "%0d bits: beside its lowest bit chose %h", W, v);

      got = std::randomize(v) with { if (v[0]) $countones(v) == 1; else $countones(v) == 0; };
      if (!got || v > 1) $fatal(1, "%0d bits: under its lowest bit chose %h", W, v);

      got = std::randomize(v) with { $onehot(v[W/2:0]); $onehot0(v[W-1:W/2]); };
      if (!got || $countones(v[W/2:0]) !== 1 || $countones(v[W-1:W/2]) > 1)
        $fatal(1, "%0d bits: by parts that overlap chose %h", W, v);

      got = std::randomize(v, w) with { $onehot(v); w == ~v; };
      if (!got || $countones(v) !== 1 || w !== ~v)
        $fatal(1, "%0d bits: beside another vector chose %h and %h", W, v, w);

      got = std::randomize(v) with { $clog2(v) == $clog2(W); };
      if (!got || $clog2(v) !== $clog2(W)) $fatal(1, "%0d bits: a logarithm chose %h", W, v);

      got = std::randomize(v) with { $countones(v) == W + 1; };
      if (got) $fatal(1, "%0d bits: more ones than bits chose %h", W, v);
    end

    if (W > 1) begin
      got = std::randomize(v, w) with { $onehot(v); $onehot(w); (v & w) == 0; };
      if (!got || $countones(v) !== 1 || $countones(w) !== 1 || (v & w) !== 0)
        $fatal(1, "%0d bits: two that share no one chose %h and %h", W, v, w);
    end
  endtask
endmodule

module Top;
  Counts #(1) of_1 ();
  Counts #(8) of_8 ();
  Counts #(63) of_63 ();
  Counts #(64) of_64 ();
  Counts #(65) of_65 ();
  Counts #(128) of_128 ();
  Counts #(256) of_256 ();

  initial begin
    of_1.check();
    of_8.check();
    of_63.check();
    of_64.check();
    of_65.check();
    of_128.check();
    of_256.check();
    $display("All checks passed");
  end
endmodule
