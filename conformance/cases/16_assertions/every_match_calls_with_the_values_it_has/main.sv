// The subroutines attached to a sequence are called at every end point of it,
// in the order they are listed in, each with the values the local variables
// have where it stands in the list and the sampled value of anything else (LRM
// 16.11). A subroutine can take a variable of the design by reference.
//
// Every sequence here is the antecedent of an implication whose consequent
// holds, so every end point counts (LRM 16.12.7). What differs is how many end
// points an attempt has and where the values come from: a window, two ways of
// an `or`, a list assigning between two calls, a `first_match`, the iterations
// of a repetition, an `intersect`, and a property asked again at later ticks.
// An attempt says which it is, and what each comes to is worked out alone from
// the recorded ticks. How often one end point come to in two ways calls is not
// asked here.
module Top;
  localparam int N = 300;
  localparam int P = 9;

  logic clk = 0;
  logic a = 0, b = 0, c = 0, d = 0;
  int v = 0, w = 0, now = 0;
  // Changes as the clock ticks, so its sampled value is the one before.
  int moving = 0;
  always #5 clk = ~clk;
  always @(posedge clk) moving <= (moving + 1) % 3;

  bit got[int], want[int];
  function automatic int Key(int p, int at, int x, int t);
    return ((p * N + at) * N + t) * 16 + x;
  endfunction
  function automatic void Hit(int p, int at, int x);
    got[Key(p, at, x, int'($time) / 10)] = 1;
  endfunction
  function automatic void Want(int p, int at, int x, int t);
    want[Key(p, at, x, t)] = 1;
  endfunction

  // The two calls of one list, which nothing of the same attempt comes between.
  int first_x[N];
  int out_of_order = 0;
  function automatic void First(int at, int x);
    first_x[at] = x;
    Hit(3, at, x);
  endfunction
  function automatic void Second(int at, int x);
    if (x != first_x[at] + 4) out_of_order++;
    Hit(3, at, x);
  endfunction

  int tally = 0, want_tally = 0;
  function automatic void Add(ref int into, input int by);
    into += by;
  endfunction

  default clocking @(posedge clk);
  endclocking

  property p_window;
    int at = now, x;
    (a, x = v) ##[1:3] (b, Hit(0, at, x)) |-> 1;
  endproperty
  property p_either;
    int at = now, x;
    ((((a, x = v) ##1 b) or (c ##1 (d, x = w + 4))), Hit(1, at, x)) |-> 1;
  endproperty
  property p_sampled;
    int at = now;
    a ##1 (b, Hit(2, at, moving)) |-> 1;
  endproperty
  property p_list;
    int at = now, x;
    ((a, x = v) ##[0:2] b, First(at, x), x = x + 4, Second(at, x)) |-> 1;
  endproperty
  property p_first;
    int at = now, x;
    (first_match((a, x = v) ##[1:3] (b, x = x + w)), Hit(4, at, x)) |-> 1;
  endproperty
  property p_sum;
    int at = now, x = 0;
    (a, x += v, Hit(5, at, x))[*1:3] |-> 1;
  endproperty
  property p_pair;
    int at = now, x;
    (((a, x = v) ##[1:3] b) intersect (c ##[1:2] d), Hit(6, at, x)) |-> 1;
  endproperty
  property p_later;
    int at = now, x;
    always [0:2] ((a, x = v) ##[1:2] (b, Hit(7, at, x)) |-> 1);
  endproperty
  property p_reference;
    int x;
    (a, x = v) ##1 (b, Add(tally, x + 1)) |-> 1;
  endproperty

  assert property (p_window);
  assert property (p_either);
  assert property (p_sampled);
  assert property (p_list);
  assert property (p_first);
  assert property (p_sum);
  assert property (p_pair);
  assert property (p_later);
  assert property (p_reference);

  logic at_a[N], at_b[N], at_c[N], at_d[N];
  int at_v[N], at_w[N];

  function automatic void Attempt(int s);
    automatic int x = at_v[s], sum = 0;
    automatic bit found = 0;
    if (at_a[s]) begin
      for (int t = s + 1; t <= s + 3; t++) if (at_b[t]) begin
        Want(0, s, x, t);
        if (!found) Want(4, s, x + at_w[t], t);
        found = 1;
      end
      for (int t = s; t <= s + 2; t++) if (at_b[t]) begin
        Want(3, s, x, t);
        Want(3, s, x + 4, t);
      end
      if (at_b[s + 1]) begin
        Want(1, s, x, s + 1);
        Want(2, s, (s + 1) % 3, s + 1);
        want_tally += x + 1;
      end
      if (at_c[s]) begin
        for (int t = s + 1; t <= s + 2; t++)
          if (at_b[t] && at_d[t]) Want(6, s, x, t);
      end
    end
    if (at_c[s] && at_d[s + 1]) Want(1, s, at_w[s + 1] + 4, s + 1);
    for (int t = s; t < s + 3 && at_a[t]; t++) begin
      sum += at_v[t];
      Want(5, s, sum, t);
    end
    for (int k = s; k <= s + 2; k++) if (at_a[k]) begin
      for (int t = k + 1; t <= k + 2; t++) if (at_b[t]) Want(7, s, at_v[k], t);
    end
  endfunction

  logic [31:0] r = 32'h2545F491;
  function automatic int Next(int below);
    r ^= r << 13;
    r ^= r >> 17;
    r ^= r << 5;
    return int'(r[30:0]) % below;
  endfunction

  initial begin
    for (int k = 0; k < N; k++) begin
      a = Next(3) != 0;
      b = Next(2) != 0;
      c = Next(3) != 0;
      d = Next(2) != 0;
      v = Next(3);
      w = Next(3);
      // Nothing begins near the end, so every attempt is over before it.
      if (k >= N - 8) {a, b, c, d} = '0;
      now = k;
      at_a[k] = a;
      at_b[k] = b;
      at_c[k] = c;
      at_d[k] = d;
      at_v[k] = v;
      at_w[k] = w;
      #10;
    end
    $finish;
  end

  final begin
    for (int s = 0; s < N - 8; s++) Attempt(s);
    foreach (want[key])
      if (!got.exists(key))
        $fatal(1, "property %0d, attempt %0d, tick %0d: no call with %0d",
               key / 16 / N / N, key / 16 / N % N, key / 16 % N, key % 16);
    foreach (got[key])
      if (!want.exists(key))
        $fatal(1, "property %0d, attempt %0d, tick %0d: a call with %0d",
               key / 16 / N / N, key / 16 / N % N, key / 16 % N, key % 16);
    if (want.num() < 1000) $fatal(1, "only %0d calls", want.num());
    if (out_of_order != 0) $fatal(1, "%0d lists out of order", out_of_order);
    if (tally !== want_tally)
      $fatal(1, "tally %0d, expected %0d", tally, want_tally);
    $display("All checks passed");
  end
endmodule
