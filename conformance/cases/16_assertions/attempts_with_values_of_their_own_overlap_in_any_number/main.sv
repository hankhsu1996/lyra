// Every attempt has copies of its own of the local variables its property
// declares (LRM 16.10), however many are evaluated at one time, and one that
// `disable iff` ends leaves nothing of them to a later one (LRM 16.12). Here an
// attempt begins at every tick and waits for tens of ticks more, so that many
// are evaluated at once, each looking for what it took as it began. Now and
// then they are all disabled.
//
// What each attempt comes to, and at which tick, is worked out alone from the
// recorded ticks. One reports nothing where the disable condition holds at any
// tick from its first to the one it would be over at.
module Top;
  localparam int N = 1600;
  localparam int P = 7;
  localparam int Tail = 90;

  logic clk = 0;
  logic rst = 0, k = 0, q = 0;
  logic [4:0] d = 0, m = 0;
  always #5 clk = ~clk;

  int passed[P][N], failed[P][N];
  int want_passed[P][N], want_failed[P][N];
  function automatic void Pass(int p);
    passed[p][int'($time) / 10]++;
  endfunction
  function automatic void Fail(int p);
    failed[p][int'($time) / 10]++;
  endfunction

  default clocking @(posedge clk);
  endclocking
  default disable iff (rst);

  property Found;
    logic [4:0] v;
    (1, v = d) ##[1:80] (m == v);
  endproperty
  assert property (Found) Pass(0); else Fail(0);

  // Each match of the first range goes on with a value of its own.
  property FoundTwice;
    logic [4:0] v, w;
    (q, v = d) |=> ##[0:70] (m == v, w = d) ##[1:3] (d == w);
  endproperty
  assert property (FoundTwice) Pass(1); else Fail(1);

  // Of the two sides, only what the right one set is read after them.
  property BothFound;
    logic [4:0] v, w;
    (((1, v = d) ##[1:75] (m == v)) and (1 ##[1:72] (k, w = d)))
        ##1 (d == w);
  endproperty
  assert property (BothFound) Pass(2); else Fail(2);

  sequence Next(local inout logic [4:0] x);
    (1, x = x + 5'd1);
  endsequence
  property NextFound(logic [4:0] from);
    logic [4:0] v;
    (1, v = from) ##1 Next(v) ##[1:70] (m == v);
  endproperty
  always @(posedge clk) begin
    automatic logic [4:0] saved = d + 5'd3;
    assert property (NextFound(saved)) Pass(3); else Fail(3);
  end

  property NeverRead;
    logic [4:0] v;
    (1, v = d) ##[1:70] k;
  endproperty
  assert property (NeverRead) Pass(4); else Fail(4);

  // A value set again at every tick by the attempt it is of.
  property Summed;
    int sum;
    (q, sum = 0) |-> (1, sum += int'(d)) [*1:80] ##1 (int'(m) == sum % 32);
  endproperty
  assert property (Summed) Pass(5); else Fail(5);

  // Nothing but their values tells apart two attempts that wait here.
  property FoundAtAnyTick;
    logic [4:0] v;
    (1, v = d) ##[1:$] (m == v);
  endproperty
  assert property (FoundAtAnyTick) Pass(6); else Fail(6);

  logic at_rst[N], at_k[N], at_q[N];
  logic [4:0] at_d[N], at_m[N];

  function automatic void Want(int p, int s, bit holds, int over);
    for (int t = s; t <= over; t++) if (at_rst[t]) return;
    if (holds) want_passed[p][over]++;
    else want_failed[p][over]++;
  endfunction

  // The first tick from `lo` to `hi` where `m` is `v` settles it, else `hi`.
  function automatic void WantFound(
      int p, int s, int lo, int hi, logic [4:0] v);
    for (int t = lo; t <= hi; t++) begin
      if (at_m[t] == v) begin
        Want(p, s, 1, t);
        return;
      end
    end
    Want(p, s, 0, hi);
  endfunction

  function automatic void WantFoundTwice(int s);
    for (int t = s + 1; t <= s + 74; t++) begin
      automatic bit open = t < s + 71;
      for (int f = t - 3; f <= t; f++) begin
        if (f <= s || f > s + 71 || at_m[f] != at_d[s]) continue;
        if (f < t && at_d[t] == at_d[f]) begin
          Want(1, s, 1, t);
          return;
        end
        if (f > t - 3) open = 1;
      end
      if (!open) begin
        Want(1, s, 0, t);
        return;
      end
    end
  endfunction

  function automatic void WantBothFound(int s);
    automatic bit lhs = 0, rhs = 0;
    // What the pairs ending at the tick before were given.
    automatic bit due[32] = '{default: 0};
    automatic bit given[32] = '{default: 0};
    for (int t = s + 1; t <= s + 76; t++) begin
      automatic bit lhs_now = t <= s + 75 && at_m[t] == at_d[s];
      automatic bit rhs_now = t <= s + 72 && at_k[t];
      automatic bit waits = 0;
      if (due[at_d[t]]) begin
        Want(2, s, 1, t);
        return;
      end
      due = '{default: 0};
      if (rhs_now && (lhs || lhs_now)) due[at_d[t]] = 1;
      if (rhs_now) given[at_d[t]] = 1;
      if (lhs_now) foreach (given[v]) if (given[v]) due[v] = 1;
      lhs |= lhs_now;
      rhs |= rhs_now;
      foreach (due[v]) waits |= due[v];
      waits |= t < s + 75 && (rhs || t < s + 72);
      waits |= t < s + 72 && (lhs || t < s + 75);
      if (!waits) begin
        Want(2, s, 0, t);
        return;
      end
    end
  endfunction

  function automatic void WantSummed(int s);
    automatic int sum = 0;
    for (int t = s + 1; t <= s + 80; t++) begin
      sum += int'(at_d[t - 1]);
      if (int'(at_m[t]) == sum % 32) begin
        Want(5, s, 1, t);
        return;
      end
    end
    Want(5, s, 0, s + 80);
  endfunction

  function automatic void Attempt(int s);
    automatic bit found = 0;
    WantFound(0, s, s + 1, s + 80, at_d[s]);
    WantBothFound(s);
    WantFound(3, s, s + 2, s + 71, at_d[s] + 5'd4);
    for (int t = s + 1; t <= s + 70 && !found; t++) begin
      found = at_k[t];
      if (found) Want(4, s, 1, t);
    end
    if (!found) Want(4, s, 0, s + 70);
    for (int t = s + 1; t < N; t++) begin
      if (at_m[t] != at_d[s]) continue;
      Want(6, s, 1, t);
      break;
    end
    if (at_q[s]) begin
      WantFoundTwice(s);
      WantSummed(s);
    end else begin
      Want(1, s, 1, s);
      Want(5, s, 1, s);
    end
  endfunction

  logic [31:0] r = 32'h2F6E2B1D;
  function automatic int Next32(int below);
    r ^= r << 13;
    r ^= r >> 17;
    r ^= r << 5;
    return int'(r[30:0]) % below;
  endfunction

  initial begin
    automatic int failures = 0, successes = 0;
    for (int i = 0; i < N; i++) begin
      rst = Next32(240) == 0;
      k = Next32(45) == 0;
      q = Next32(4) != 0;
      d = 5'(Next32(32));
      m = 5'(Next32(3) == 0 ? Next32(8) : Next32(32));
      at_rst[i] = rst;
      at_k[i] = k;
      at_q[i] = q;
      at_d[i] = d;
      at_m[i] = m;
      @(negedge clk);
    end
    for (int s = 0; s < N - Tail; s++) Attempt(s);
    for (int p = 0; p < P; p++) begin
      for (int t = 0; t < N - Tail; t++) begin
        if (passed[p][t] != want_passed[p][t])
          $fatal(1, "property %0d at %0d: %0d successes, expected %0d", p, t,
                 passed[p][t], want_passed[p][t]);
        if (failed[p][t] != want_failed[p][t])
          $fatal(1, "property %0d at %0d: %0d failures, expected %0d", p, t,
                 failed[p][t], want_failed[p][t]);
        successes += want_passed[p][t];
        failures += want_failed[p][t];
      end
    end
    if (successes < 1000 || failures < 100)
      $fatal(1, "%0d successes and %0d failures drawn", successes, failures);
    $display("All checks passed");
    $finish;
  end
endmodule
