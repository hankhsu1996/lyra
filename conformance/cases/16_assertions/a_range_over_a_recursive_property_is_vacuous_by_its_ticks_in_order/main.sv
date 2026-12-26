// `always` and `eventually` over a range of ticks are asked something
// nonvacuously by what their operand is asked from one of those ticks only where
// it decided nothing from the ones before: did not fail from any for `always`,
// and did not hold from any for `eventually` (LRM 16.14.8 p to u). A pass that
// is vacuous runs no action once those are off (LRM 20.11), so the order the
// ticks come in is seen, and not the order their answers do. Here the operand is
// the property the range stands in, asked again (LRM 16.12.17), until `c` has it
// ask `Ends`, which from one tick is known to be asked something at once and
// from another only two ticks later.
//
// `eventually` can hold before it is known whether the operand was asked
// something from an earlier tick, and nothing says what a pass told by then is.
// No attempt starts where one could be.
//
// The values follow a fixed scramble, worked out ahead. What a property comes to
// from each tick, whether it is asked something there, and the first tick that
// can be known at, are read off them from the last tick back.
module Top;
  localparam int N = 1000;
  // At the ticks past the last counted every property ends at once and is asked
  // nothing, so that every attempt counted has its answer.
  localparam int All = N + 8;

  logic clk = 0;
  logic from_some = 0, from_every = 0, from_ever = 0;
  logic g = 0, h = 0, e = 0, b = 0, c = 0;
  int some_held, some_failed, every_held, every_failed, ever_failed;

  default clocking @(posedge clk);
  endclocking

  property Ends;
    ((g ##2 h) or e) |-> b;
  endproperty
  property Some;
    if (c) Ends else eventually [1:2] Some;
  endproperty
  property Every;
    if (c) Ends else always [1:2] Every;
  endproperty
  property Ever;
    if (c) Ends else always [1:$] Ever;
  endproperty

  assert property (from_some |-> Some) some_held++; else some_failed++;
  assert property (from_every |-> Every) every_held++; else every_failed++;
  assert property (from_ever |-> Ever) else ever_failed++;

  bit at_g[All], at_h[All], at_e[All], at_b[All], at_c[All];
  bit start[All];

  typedef struct {
    bit holds;
    bit asked;
    int known;
    // An action could be told it was asked nothing where it was.
    bit unsettled;
  } answer_t;

  function automatic answer_t EndsAt(int k);
    bit late = k < N && at_g[k] && at_h[k + 2];
    bit fails_at_once = at_e[k] && !at_b[k];
    EndsAt.holds = !fails_at_once && !(late && !at_b[k + 2]);
    EndsAt.asked = at_e[k] || late;
    EndsAt.known = at_g[k] && !fails_at_once ? k + 2 : k;
    EndsAt.unsettled = 0;
  endfunction

  // What a range over the two ticks that came to `first` and `second` does,
  // decided by one of them that comes to `decides`.
  function automatic answer_t Over(answer_t first, answer_t second, bit decides);
    bit by_first = first.holds == decides;
    bit by_second = second.holds == decides;
    Over.holds = by_first || by_second ? decides : !decides;
    Over.asked = first.asked || (!by_first && second.asked);
    Over.known = first.known > second.known ? first.known : second.known;
    if (by_first && first.known < Over.known) Over.known = first.known;
    if (by_second && second.known < Over.known) Over.known = second.known;
    Over.unsettled = first.unsettled || second.unsettled ||
        first.known > Over.known;
  endfunction

  int want_some_held, want_some_failed, want_every_held, want_every_failed;
  int want_ever_failed;

  function automatic void WorkOut;
    answer_t some[All], every[All];
    bit ever_fails = 0;
    for (int k = All - 1; k >= 0; k--) begin
      answer_t ends = EndsAt(k);
      some[k] = at_c[k] ? ends : Over(some[k + 1], some[k + 2], 1);
      every[k] = at_c[k] ? ends : Over(every[k + 1], every[k + 2], 0);
      start[k] = k < N && !some[k].unsettled;
      if (start[k]) begin
        want_some_held += 32'(some[k].holds && some[k].asked);
        want_some_failed += 32'(!some[k].holds);
      end
      if (k < N) begin
        want_every_held += 32'(every[k].holds && every[k].asked);
        want_every_failed += 32'(!every[k].holds);
        want_ever_failed += 32'(at_c[k] ? !ends.holds : ever_fails);
      end
      if (at_c[k] && !ends.holds) ever_fails = 1;
    end
  endfunction

  function automatic void Expect(string what, int seen, int want);
    if (want == 0 || want == N) $fatal(1, "%s: one answer only", what);
    if (seen !== want) $fatal(1, "%s: %0d, expected %0d", what, seen, want);
  endfunction

  initial begin
    automatic logic [31:0] r = 32'h2545_f491;
    for (int k = 0; k < All; k++) begin
      r ^= r << 13;
      r ^= r >> 17;
      r ^= r << 5;
      at_g[k] = k < N && r[2];
      at_h[k] = k < N && r[6:5] == 0;
      at_e[k] = k < N && r[9:8] == 0;
      at_b[k] = r[13];
      at_c[k] = k >= N || r[17:16] == 0;
    end
    // Nothing is asked in the last ticks that `Ever` is counted from failing by,
    // so that both its answers are seen.
    for (int k = N - 100; k < N; k++) at_b[k] = 1;
    WorkOut();
    $assertvacuousoff(0);
    for (int k = 0; k < All; k++) begin
      from_some = start[k];
      from_every = k < N;
      from_ever = k < N;
      g = at_g[k];
      h = at_h[k];
      e = at_e[k];
      b = at_b[k];
      c = at_c[k];
      #5 clk = 1;
      #5 clk = 0;
    end
    Expect("some held", some_held, want_some_held);
    Expect("some failed", some_failed, want_some_failed);
    Expect("every held", every_held, want_every_held);
    Expect("every failed", every_failed, want_every_failed);
    Expect("ever failed", ever_failed, want_ever_failed);
    $display("All checks passed");
    $finish;
  end
endmodule
