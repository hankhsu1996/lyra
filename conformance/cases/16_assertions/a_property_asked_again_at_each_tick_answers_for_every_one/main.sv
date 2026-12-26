// `p until q` asks at each tick whether `q` holds from there and, while it does
// not, whether `p` does (LRM 16.12.12), and a recursive property asks for itself
// again from a later tick (LRM 16.12.17). Where what is asked itself takes a
// tick to be known, the evaluations from several ticks are under way at once and
// each answers for its own tick, so an attempt holds or fails by all of them
// together however late the first of them is known.
//
// The values follow a fixed scramble. What the property comes to from each tick
// is read off the recorded ticks from the last one back, and the attempts that
// failed and held are counted against it. As the run ends a weak one still
// waiting holds and a strong one fails (Annex F.5.3.1).
module Top;
  localparam int N = 500;
  localparam int P = 9;

  logic clk = 0;
  logic a = 0, b = 0, c = 0;
  int failed[P], held[P];

  function automatic void Fail(int p);
    failed[p]++;
  endfunction
  function automatic void Hold(int p);
    held[p]++;
  endfunction

  default clocking @(posedge clk);
  endclocking

  property Until(property p, property q);
    q or (p and (1'b1 |=> Until(p, q)));
  endproperty
  property UntilWith(property p, property q);
    p and (q or (nexttime UntilWith(p, q)));
  endproperty
  // Each asks for the other, and `c` ends it.
  property Even;
    c or ((a |=> b) and (1'b1 |=> Odd));
  endproperty
  property Odd;
    c or ((b |=> !a) and (1'b1 |=> Even));
  endproperty

  assert property ((b |=> c) until (a ##1 b)) Hold(0); else Fail(0);
  assert property ((b |=> c) s_until (a ##1 b)) Hold(1); else Fail(1);
  assert property ((b |=> c) until_with (a ##1 b)) Hold(2); else Fail(2);
  assert property ((b |=> c) s_until_with (a ##1 b)) Hold(3); else Fail(3);
  assert property (not ((b |=> c) until (a ##1 b))) Hold(4); else Fail(4);
  assert property (Until(b |=> c, a ##1 b)) Hold(5); else Fail(5);
  assert property (UntilWith(b |=> c, a ##1 b)) Hold(6); else Fail(6);
  assert property (Even) Hold(7); else Fail(7);
  assert property (a |-> ((b |=> c) until (a ##1 b))) Hold(8); else Fail(8);

  logic at_a[N], at_b[N], at_c[N];

  // Whether `x` at one tick asks for `y` at the next, and gets it.
  function automatic bit Then(logic x, int next, logic y);
    return !x || next == N || y;
  endfunction

  function automatic void Expect;
    int want[P];
    // What each came to from the tick after, a run over holding what is weak.
    bit until_w = 1, until_s = 0, with_w = 1, with_s = 0, even = 1, odd = 1;
    foreach (want[p]) want[p] = 0;
    for (int k = N - 1; k >= 0; k--) begin
      logic next_a = k + 1 < N ? at_a[k + 1] : 0;
      logic next_b = k + 1 < N ? at_b[k + 1] : 0;
      logic next_c = k + 1 < N ? at_c[k + 1] : 0;
      bit p = Then(at_b[k], k + 1, next_c);
      bit q = at_a[k] && (k + 1 == N || next_b);
      bit from_even = at_c[k] || (Then(at_a[k], k + 1, next_b) && odd);
      bit from_odd = at_c[k] || (Then(at_b[k], k + 1, !next_a) && even);
      until_w = q || (p && until_w);
      until_s = q || (p && until_s);
      with_w = p && (q || with_w);
      with_s = p && (q || with_s);
      even = from_even;
      odd = from_odd;
      want[0] += 32'(until_w);
      want[1] += 32'(until_s);
      want[2] += 32'(with_w);
      want[3] += 32'(with_s);
      want[4] += 32'(!until_w);
      want[5] += 32'(until_w);
      want[6] += 32'(with_w);
      want[7] += 32'(even);
      want[8] += 32'(!at_a[k] || until_w);
    end
    foreach (want[p]) begin
      if (want[p] == 0 || want[p] == N) $fatal(1, "%0d: one answer only", p);
      if (held[p] !== want[p] || failed[p] !== N - want[p]) begin
        $fatal(1, "%0d: %0d held and %0d failed, expected %0d held of %0d", p,
               held[p], failed[p], want[p], N);
      end
    end
  endfunction

  initial begin
    automatic logic [31:0] r = 32'h2545_f491;
    for (int k = 0; k < N; k++) begin
      r ^= r << 13;
      r ^= r >> 17;
      r ^= r << 5;
      a = r[3:2] == 0;
      b = r[9:8] != 0;
      c = r[15:14] != 0;
      at_a[k] = a;
      at_b[k] = b;
      at_c[k] = c;
      #5 clk = 1;
      #5 clk = 0;
    end
    $finish;
  end

  final begin
    Expect();
    $display("All checks passed");
  end
endmodule
