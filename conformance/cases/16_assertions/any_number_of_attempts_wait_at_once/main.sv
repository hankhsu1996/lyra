// An attempt begins at every tick (LRM 16.14.5) and goes on until its own ticks
// answer it (Annex F), however many others are under way by then, and each that
// fails or holds runs its statement for itself (LRM 16.14.1). So a long wait
// gathers attempts without bound: ones that began at different ticks and end
// apart, and ones that all wait for the same thing and end together. An attempt
// that begins after others have ended is none of them, whatever they were still
// waiting for as they did.
//
// Turning the assertions off lets those under way go on, and a kill ends every
// one of them with no answer (LRM 20.11).
//
// What each attempt comes to is read off the recorded ticks one attempt at a
// time, each property by its own loop, and the statements that ran in each step
// are counted against it. An attempt still under way as the run ends holds, or
// fails where its sequence is strong (Annex F.5.3.1).
module Top;
  // The run ends while those of a stretch gather.
  localparam int N = 5 * 280 + 120;
  localparam int P = 4;
  localparam int Longest = 100;

  logic clk = 0;
  logic a = 0, b = 0, c = 0;

  int got_fail[P][N + 1], got_pass[P][N + 1];
  int want_fail[P][N + 1], want_pass[P][N + 1];

  function automatic void Fail(int p);
    got_fail[p][int'($time) / 10]++;
  endfunction
  function automatic void Pass(int p);
    got_pass[p][int'($time) / 10]++;
  endfunction

  assert property (@(posedge clk) a |-> ##[1:Longest] b) Pass(0); else Fail(0);
  assert property (@(posedge clk) a |-> strong(##[1:$] b)) Pass(1);
  else Fail(1);
  assert property (@(posedge clk) a |-> !c until b) Pass(2); else Fail(2);
  // Each attempt is told apart from the rest by the value it began with.
  property SeesWhatItBeganWith;
    int began;
    @(posedge clk) (a, began = int'($sampled($time)) / 10) |->
        ##[1:Longest] b && began >= 0;
  endproperty
  assert property (SeesWhatItBeganWith) Pass(3); else Fail(3);

  // What was seen at each tick, whether the attempt beginning there is checked,
  // and whether a kill came before the next.
  logic at_a[N], at_b[N], at_c[N];
  logic checks[N], killed_after[N];

  typedef enum {FAILS, HOLDS} answer_t;

  // What the attempt beginning at tick `s` comes to, and the tick it does.
  function automatic answer_t Answer(int p, int s, output int at);
    at = s;
    if (!at_a[s]) return HOLDS;
    case (p)
      0, 3: begin
        for (at = s + 1; at < N; at++) begin
          if (at_b[at]) return HOLDS;
          if (at == s + Longest) return FAILS;
        end
        return HOLDS;
      end
      1: begin
        for (at = s + 1; at < N; at++) if (at_b[at]) return HOLDS;
        return FAILS;
      end
      2: begin
        for (at = s; at < N; at++) begin
          if (at_b[at]) return HOLDS;
          if (at_c[at]) return FAILS;
        end
        return HOLDS;
      end
    endcase
  endfunction

  // How many of a property are under way at once, at the most.
  int most_at_once[P];

  function automatic void ExpectAll(int p);
    int under_way[N + 1];
    int now = 0;
    for (int s = 0; s < N; s++) begin
      int at, last;
      answer_t answer = Answer(p, s, at);
      if (!checks[s]) continue;
      // The last tick after which it is still under way.
      for (last = s; last < at && !killed_after[last]; last++);
      under_way[s]++;
      under_way[last]--;
      if (last != at) continue;
      if (answer == FAILS) want_fail[p][at]++;
      else want_pass[p][at]++;
    end
    for (int k = 0; k < N; k++) begin
      now += under_way[k];
      if (now > most_at_once[p]) most_at_once[p] = now;
    end
  endfunction

  always #5 clk = ~clk;

  logic [31:0] r = 32'h2545F491;
  function automatic int Next(int below);
    r ^= r << 13;
    r ^= r >> 17;
    r ^= r << 5;
    return int'(r[30:0]) % below;
  endfunction

  initial begin
    automatic logic on = 1;
    for (int k = 0; k < N; k++) begin
      // In the first half of each stretch nothing answers those that wait, so
      // they gather. What then comes first answers them all, one way in one
      // stretch and the other in the next.
      automatic int in = k % 280;
      a = Next(8) != 0;
      b = in > 180 && Next(3) == 0;
      c = in > 180 && Next(5) == 0;
      if (in == 180) begin
        b = (k / 280) % 2 == 0;
        c = !b;
      end
      #1;
      at_a[k] = a;
      at_b[k] = b;
      at_c[k] = c;
      checks[k] = on;
      killed_after[k] = 0;
      #6;
      // One stretch loses all it has gathered, and another goes on with those
      // it has while no more begin.
      if (k == 2 * 280 + 150) begin
        $assertkill;
        killed_after[k] = 1;
        on = 0;
      end
      if (k == 3 * 280 + 150) begin
        $assertoff;
        on = 0;
      end
      if (in == 160) begin
        $asserton;
        on = 1;
      end
      #(10 * (k + 1) - $time);
    end
    $finish;
  end

  final begin
    for (int p = 0; p < P; p++) begin
      automatic int failed = 0, held = 0, together = 0;
      ExpectAll(p);
      for (int k = 0; k <= N; k++) begin
        if (got_fail[p][k] !== want_fail[p][k])
          $fatal(1, "property %0d, tick %0d: %0d failed, expected %0d", p, k,
                 got_fail[p][k], want_fail[p][k]);
        if (got_pass[p][k] !== want_pass[p][k])
          $fatal(1, "property %0d, tick %0d: %0d held, expected %0d", p, k,
                 got_pass[p][k], want_pass[p][k]);
        failed += want_fail[p][k];
        held += want_pass[p][k];
        if (want_fail[p][k] > together) together = want_fail[p][k];
      end
      // The stimulus reaches what the case is about.
      if (failed < 50 || held < 50 || most_at_once[p] < 80)
        $fatal(1, "property %0d: %0d failed, %0d held, %0d at once", p, failed,
               held, most_at_once[p]);
      if ((p == 1 || p == 2) && together < 80)
        $fatal(1, "property %0d: %0d failed together at most", p, together);
    end
    $display("All checks passed");
  end
endmodule
