// The property operators over time, each weak and strong (LRM 16.12.10 to
// 16.12.14). `nexttime[n] p` holds where p holds n ticks on, `always[m:n] p`
// where p holds at every tick of the range and `eventually[m:n] p` where it
// holds at one; `p until q` where p holds at every tick before q does, and
// `p until_with q` up to and including that tick. A weak operator holds when
// the run ends before it is decided, and a strong one fails (LRM 16.12.10,
// Annex F.5.3.1): each property below is decided for one attempt before the
// run ends, and still undecided for the other.
//
// `accept_on(b) p` holds, and `reject_on(b) p` fails, as soon as b holds while
// p is evaluated, read at every time step from the sampled values (LRM
// 16.12.14); the `sync_` forms read b only at the ticks of the clock, so a b
// rising and falling between two ticks is seen by the first and not the
// second.
//
// A property may name itself after a positive delay (LRM 16.12.17), so
// `stays(p)` below is `p` now and again at every later tick. Each actual of
// such an instance may be a formal of the property, or read no formal of it:
// `alternates(p, q)` passes its two formals on exchanged, so it is `p`, then
// `q`, then `p` again, `rotates(p, q, r)` passes its three on rotated, so it is
// `p`, `q` and `r` in turn, and `stays_on(p)` is `p` now and `y` at every later
// tick. Each holds alike asserted after an antecedent or as the whole property.
// Two properties may name each other in the same way, so `on_y` is `y`, then
// `z`, then `y` again, as `alternates(y, z)` is. A property whose body is an
// instance of another is that instance, whether or not it declares a local
// variable to pass on: `y_for_from(n)` is `y` at each of n ticks, and
// `y_again`, which a recursion reaches, is `y_via`, which it repeats. So is
// `y_chosen`, whose `case` has only a default (LRM 16.12.16).
module Top;
  logic clk = 0;
  logic s = 0, x = 0, y = 0, z = 0, w = 0, r = 0;

  always #5 clk = ~clk;

  // Ticks k = 0..11 land at 10k + 5, and each value is written at 10k, so the
  // tick reads it sampled. The run ends at 120, before a thirteenth tick.
  localparam logic [0:11] S = 12'b010000010000;
  localparam logic [0:11] X = 12'b000100100000;
  localparam logic [0:11] Y = 12'b011110011111;
  localparam logic [0:11] Z = 12'b011000011111;
  localparam logic [0:11] W = 12'b000100000000;

  initial begin
    for (int k = 0; k < 12; k++) begin
      s = S[k];
      x = X[k];
      y = Y[k];
      z = Z[k];
      w = W[k];
      #10;
    end
  end

  // `r` rises and falls between the ticks at 25 and 35, and holds at the tick
  // at 95.
  initial begin
    #32 r = 1;
    #2 r = 0;
    #56 r = 1;
    #10 r = 0;
  end

  initial #120 $finish;

  property stays(p);
    p and nexttime stays(p);
  endproperty

  property alternates(p, q);
    p and nexttime alternates(q, p);
  endproperty

  property rotates(p, q, r);
    p and nexttime rotates(q, r, p);
  endproperty

  property stays_on(p);
    p and nexttime stays_on(y);
  endproperty

  property on_y;
    y and nexttime on_z;
  endproperty

  property on_z;
    z and nexttime on_y;
  endproperty

  property y_via;
    y and nexttime y_chosen;
  endproperty

  property y_chosen;
    case (1'b1)
      default: y_again;
    endcase
  endproperty

  property y_again;
    y_via;
  endproperty

  property stays_through(p);
    stays(p);
  endproperty

  property y_for(local input int n);
    (n == 0) or ((n > 0 && y) and nexttime y_for(n - 1));
  endproperty

  property y_for_from(local input int n);
    y_for(n);
  endproperty

  int next_pass = 0, next_fail = 0, s_next_pass = 0, s_next_fail = 0;
  int always_short_pass = 0, always_short_fail = 0;
  int always_pass = 0, always_fail = 0, s_always_pass = 0, s_always_fail = 0;
  int forever_pass = 0, forever_fail = 0;
  int eventually_pass = 0, eventually_fail = 0;
  int s_eventually_pass = 0, s_eventually_fail = 0;
  int s_ever_pass = 0, s_ever_fail = 0;
  int until_pass = 0, until_fail = 0, s_until_pass = 0, s_until_fail = 0;
  int with_pass = 0, with_fail = 0, s_with_pass = 0, s_with_fail = 0;
  int accept_pass = 0, accept_fail = 0;
  int sync_accept_pass = 0, sync_accept_fail = 0;
  int reject_pass = 0, reject_fail = 0;
  int sync_reject_pass = 0, sync_reject_fail = 0;
  int stays_pass = 0, stays_fail = 0;
  int stays_whole_pass = 0, stays_whole_fail = 0;
  int alternates_pass = 0, alternates_fail = 0;
  int alternates_whole_pass = 0, alternates_whole_fail = 0;
  int rotates_pass = 0, rotates_fail = 0;
  int stays_on_pass = 0, stays_on_fail = 0;
  int mutual_pass = 0, mutual_fail = 0;
  int via_pass = 0, via_fail = 0;
  int through_pass = 0, through_fail = 0;
  int y_for_pass = 0, y_for_fail = 0;

  // `s` holds at k = 1 and 7, so two attempts of each are not vacuous; the
  // other ten succeed vacuously at their start.
  a_next: assert property (@(posedge clk) s |-> nexttime[5] x)
      next_pass++;
    else
      next_fail++;
  a_s_next: assert property (@(posedge clk) s |-> s_nexttime[5] x)
      s_next_pass++;
    else
      s_next_fail++;
  a_always_short: assert property (@(posedge clk) s |-> always[1:3] y)
      always_short_pass++;
    else
      always_short_fail++;
  a_always: assert property (@(posedge clk) s |-> always[2:5] y)
      always_pass++;
    else
      always_fail++;
  a_s_always: assert property (@(posedge clk) s |-> s_always[2:5] y)
      s_always_pass++;
    else
      s_always_fail++;
  a_forever: assert property (@(posedge clk) s |-> always y)
      forever_pass++;
    else
      forever_fail++;
  a_eventually: assert property (@(posedge clk) s |-> eventually[3:6] x)
      eventually_pass++;
    else
      eventually_fail++;
  a_s_eventually: assert property (@(posedge clk) s |-> s_eventually[3:6] x)
      s_eventually_pass++;
    else
      s_eventually_fail++;
  a_s_ever: assert property (@(posedge clk) s |-> s_eventually x)
      s_ever_pass++;
    else
      s_ever_fail++;
  a_until: assert property (@(posedge clk) s |-> z until w)
      until_pass++;
    else
      until_fail++;
  a_s_until: assert property (@(posedge clk) s |-> z s_until w)
      s_until_pass++;
    else
      s_until_fail++;
  a_with: assert property (@(posedge clk) s |-> z until_with w)
      with_pass++;
    else
      with_fail++;
  a_s_with: assert property (@(posedge clk) s |-> z s_until_with w)
      s_with_pass++;
    else
      s_with_fail++;
  a_accept: assert property (@(posedge clk) s |-> accept_on(r) always[0:4] y)
      accept_pass++;
    else
      accept_fail++;
  a_sync_accept:
    assert property (@(posedge clk) s |-> sync_accept_on(r) always[0:4] y)
        sync_accept_pass++;
      else
        sync_accept_fail++;
  a_reject: assert property (@(posedge clk) s |-> reject_on(r) always[0:3] y)
      reject_pass++;
    else
      reject_fail++;
  a_sync_reject:
    assert property (@(posedge clk) s |-> sync_reject_on(r) always[0:3] y)
        sync_reject_pass++;
      else
        sync_reject_fail++;
  a_stays: assert property (@(posedge clk) s |-> stays(y))
      stays_pass++;
    else
      stays_fail++;
  a_stays_whole: assert property (@(posedge clk) stays(y))
      stays_whole_pass++;
    else
      stays_whole_fail++;
  a_alternates: assert property (@(posedge clk) s |-> alternates(y, z))
      alternates_pass++;
    else
      alternates_fail++;
  a_alternates_whole: assert property (@(posedge clk) alternates(y, z))
      alternates_whole_pass++;
    else
      alternates_whole_fail++;
  a_rotates: assert property (@(posedge clk) s |-> rotates(y, !x, x || y))
      rotates_pass++;
    else
      rotates_fail++;
  a_stays_on: assert property (@(posedge clk) stays_on(x))
      stays_on_pass++;
    else
      stays_on_fail++;
  a_mutual: assert property (@(posedge clk) s |-> on_y)
      mutual_pass++;
    else
      mutual_fail++;
  a_via: assert property (@(posedge clk) s |-> y_via)
      via_pass++;
    else
      via_fail++;
  a_through: assert property (@(posedge clk) s |-> stays_through(y))
      through_pass++;
    else
      through_fail++;
  a_y_for: assert property (@(posedge clk) s |-> y_for_from(5))
      y_for_pass++;
    else
      y_for_fail++;

  function automatic void check(string name, int passes, int fails,
                                int want_passes, int want_fails);
    if (passes !== want_passes || fails !== want_fails)
      $fatal(1, "%s held %0d and failed %0d times, expected %0d and %0d", name,
             passes, fails, want_passes, want_fails);
  endfunction

  final begin
    // `x` holds at k = 3 and 6, `y` at 1..4 and 7..11, `z` at 1, 2 and 7..11,
    // `w` at 3.
    //
    // From 1 the tick five on is 6; from 7 it is past the end of the run.
    check("nexttime[5] x", next_pass, next_fail, 12, 0);
    check("s_nexttime[5] x", s_next_pass, s_next_fail, 11, 1);
    check("always[1:3] y", always_short_pass, always_short_fail, 12, 0);
    // From 1 `y` does not hold at 5; from 7 the range reaches past the end.
    check("always[2:5] y", always_pass, always_fail, 11, 1);
    check("s_always[2:5] y", s_always_pass, s_always_fail, 10, 2);
    check("always y", forever_pass, forever_fail, 11, 1);
    // From 1 `x` holds at 6; from 7 it holds nowhere in the range.
    check("eventually[3:6] x", eventually_pass, eventually_fail, 12, 0);
    check("s_eventually[3:6] x", s_eventually_pass, s_eventually_fail, 11, 1);
    check("s_eventually x", s_ever_pass, s_ever_fail, 11, 1);
    // From 1 `w` holds at 3, where `z` does not; from 7 `w` never holds.
    check("z until w", until_pass, until_fail, 12, 0);
    check("z s_until w", s_until_pass, s_until_fail, 11, 1);
    check("z until_with w", with_pass, with_fail, 11, 1);
    check("z s_until_with w", s_with_pass, s_with_fail, 10, 2);
    // From 1 `y` would fail at 5 and would hold at 4, but `r` rises at 32;
    // from 7 `r` holds at 95.
    check("accept_on(r) always[0:4] y", accept_pass, accept_fail, 12, 0);
    check("sync_accept_on(r) always[0:4] y", sync_accept_pass,
          sync_accept_fail, 11, 1);
    check("reject_on(r) always[0:3] y", reject_pass, reject_fail, 10, 2);
    check("sync_reject_on(r) always[0:3] y", sync_reject_pass,
          sync_reject_fail, 11, 1);
    // From 1 `y` does not hold at 5; from 7 it holds to the end.
    check("stays(y)", stays_pass, stays_fail, 11, 1);
    // Every attempt from 0 to 6 meets a tick where `y` does not hold; those
    // from 7 on find it holding to the end.
    check("stays(y) as the whole property", stays_whole_pass,
          stays_whole_fail, 5, 7);
    // From 1 `z` does not hold at 4; from 7 `y` and `z` hold to the end.
    check("alternates(y, z)", alternates_pass, alternates_fail, 11, 1);
    // Every attempt from 0 to 6 meets a tick where the one it reads does not
    // hold; those from 7 on find `y` and `z` holding to the end.
    check("alternates(y, z) as the whole property", alternates_whole_pass,
          alternates_whole_fail, 5, 7);
    // From 1 the property reads `y` at 1, 4, 7 and 10, `!x` at 2, 5, 8 and
    // 11, and `x || y` at 3, 6 and 9, and each holds there; from 7 it reads the
    // same ones from 7 on. A recursion that went back to its first step after
    // two would read `y` at 3 and 5, and fail at 5.
    check("rotates(y, !x, x || y)", rotates_pass, rotates_fail, 12, 0);
    // Only the attempts from 3 and 6 find `x` holding at their start. From 3
    // `y` does not hold at 5; from 6 it holds to the end, where `x` does not.
    check("stays_on(x)", stays_on_pass, stays_on_fail, 1, 11);
    check("on_y", mutual_pass, mutual_fail, 11, 1);
    check("y_via", via_pass, via_fail, 11, 1);
    check("stays_through(y)", through_pass, through_fail, 11, 1);
    // From 1 `y` does not hold at 5, the fifth tick; from 7 it holds at 7 to
    // 11, and the run ends before the tick where `n` is 0.
    check("y_for_from(5)", y_for_pass, y_for_fail, 11, 1);
    $display("All checks passed");
  end
endmodule
