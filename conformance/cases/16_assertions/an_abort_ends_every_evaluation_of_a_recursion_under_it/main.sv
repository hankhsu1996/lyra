// The condition of an abort settles whatever is evaluated under it and has no
// answer yet (LRM 16.12.14), and a recursive property is evaluated anew at a
// later tick within itself (LRM 16.12.17), so one abort settles all of an
// attempt's evaluations, at whatever tick each began. Of several aborts whose
// conditions hold in one time step the outermost decides.
module Top;
  logic clk = 0;
  logic q = 1;
  logic r = 1;
  logic stop = 0;
  logic pulse = 0;
  logic both = 0;
  logic never = 0;
  logic held = 0;
  int unsigned passes[string][$];
  int unsigned fails[string][$];

  // The posedges are at 5, 15, 25 and on. A pulse is sampled true where it
  // ends, at 33 and at 53, since its value is the one the step begins with.
  initial repeat (30) #5 clk = !clk;
  initial begin
    #32 pulse = 1;
    #1 pulse = 0;
    #19 both = 1;
    #1 both = 0;
  end
  // `stop` is sampled true at 75 alone, and `q` false from 95 on.
  initial begin
    #70 stop = 1;
    #10 stop = 0;
    #10 q = 0;
  end

  // Sampled true at every time step from 40 to 62, ticks among them.
  initial begin
    #38 held = 1;
    #24 held = 0;
  end

  // Sampled false at 25, 55, 85 and on.
  initial forever begin
    #20 r = 0;
    #10 r = 1;
  end

  default clocking @(posedge clk); endclocking

  function automatic void Pass(string what);
    passes[what].push_back(int'($time));
  endfunction
  function automatic void Fail(string what);
    fails[what].push_back(int'($time));
  endfunction

  property accepted;
    accept_on (pulse) (q and (1'b1 |=> accepted));
  endproperty
  property rejected;
    reject_on (pulse) (q and (1'b1 |=> rejected));
  endproperty
  property accepted_at_a_tick;
    sync_accept_on (stop) (q and (1'b1 |=> accepted_at_a_tick));
  endproperty
  property not_seen_at_a_tick;
    sync_reject_on (pulse) (q and (1'b1 |=> not_seen_at_a_tick));
  endproperty

  // The abort is on the way to the next evaluation, or around the whole.
  property only_from_the_next;
    q and (1'b1 |=> accept_on (pulse) (only_from_the_next));
  endproperty
  property around;
    q and (1'b1 |=> around);
  endproperty

  // One that has no abort itself stands under that of the one that asked it.
  property outside;
    q and (1'b1 |=> inside_one);
  endproperty
  property inside_one;
    accept_on (pulse) (q and (1'b1 |=> outside));
  endproperty

  // Two whose conditions hold in one time step, each inside the other in turn.
  property outer_accepts;
    accept_on (both) (q and (1'b1 |=> outer_rejects));
  endproperty
  property outer_rejects;
    reject_on (both) (q and (1'b1 |=> outer_accepts));
  endproperty

  property then_outer_accepts;
    q and (1'b1 |=> outer_accepts);
  endproperty

  // One evaluation that needs two of the next tick.
  property left;
    accept_on (pulse) ((q |=> left) and (q |=> right));
  endproperty
  property right;
    accept_on (never) ((q |=> right) and (q |=> left));
  endproperty

  // One tick's evaluation of `shared` is asked for under the abort and apart
  // from it, by two evaluations of one attempt.
  property shared;
    (r |=> shared) and (q |=> guarded);
  endproperty
  property guarded;
    reject_on (both) (r |=> shared);
  endproperty

  property until_then;
    accept_on (pulse) ((q |=> until_then) until (stop));
  endproperty

  // The abort is over one part of each evaluation, and its condition goes on
  // holding for several ticks while the other part waits for the next.
  property beside_what_ends;
    q and (accept_on (held) (r |=> beside_what_ends)) and
        (1'b1 |=> beside_what_ends);
  endproperty

  // One settled by its abort was asked nothing (LRM 16.14.8).
  property asked_nothing;
    accept_on (pulse) (q and (1'b1 |=> asked_nothing));
  endproperty

  assert property (accepted) Pass("accepted"); else Fail("accepted");
  assert property (rejected) Pass("rejected"); else Fail("rejected");
  assert property (accepted_at_a_tick) Pass("at a tick");
    else Fail("at a tick");
  assert property (not_seen_at_a_tick) Pass("not seen"); else Fail("not seen");
  assert property (only_from_the_next) Pass("from the next");
    else Fail("from the next");
  assert property (reject_on (pulse) (around)) Pass("around");
    else Fail("around");
  assert property (outer_accepts) Pass("outer accepts");
    else Fail("outer accepts");
  assert property (outer_rejects) Pass("outer rejects");
    else Fail("outer rejects");
  assert property (outside) Pass("outside"); else Fail("outside");
  assert property (then_outer_accepts) Pass("then accepts");
    else Fail("then accepts");
  assert property (left) Pass("needs two"); else Fail("needs two");
  assert property (shared) Pass("shared"); else Fail("shared");
  assert property (until_then) Pass("until"); else Fail("until");
  assert property (beside_what_ends) Pass("beside"); else Fail("beside");
  Vacuous: assert property (asked_nothing) Pass("asked nothing");
    else Fail("asked nothing");
  initial $assertvacuousoff(0, Vacuous);

  function automatic int CountAt(int unsigned told[$], int unsigned at);
    int unsigned found[$] = told.find(t) with (t == at);
    return found.size();
  endfunction
  task automatic Expect(string name, int unsigned at, int pass, int fail);
    if (!passes.exists(name)) passes[name] = {};
    if (!fails.exists(name)) fails[name] = {};
    if (CountAt(passes[name], at) != pass || CountAt(fails[name], at) != fail)
      $fatal(1, "%s at %0d: %p, %p", name, at, passes[name], fails[name]);
  endtask
  task automatic ExpectAll(string name, int pass, int fail);
    if (!passes.exists(name)) passes[name] = {};
    if (!fails.exists(name)) fails[name] = {};
    if (passes[name].size() != pass || fails[name].size() != fail)
      $fatal(1, "%s: %p, %p", name, passes[name], fails[name]);
  endtask

  // The attempts of 5, 15 and 25 stand at 33, and five do at 53. At 95 `q` is
  // false, so those still there fail, and each of 105 through 145 at its own.
  initial begin
    #150;
    Expect("accepted", 33, 3, 0);
    Expect("accepted", 95, 0, 7);
    ExpectAll("accepted", 3, 12);
    Expect("rejected", 33, 0, 3);
    Expect("rejected", 95, 0, 7);
    ExpectAll("rejected", 0, 15);
    // The attempt of 75 is settled at its first tick.
    Expect("at a tick", 75, 8, 0);
    Expect("at a tick", 95, 0, 2);
    ExpectAll("at a tick", 8, 7);
    Expect("not seen", 95, 0, 10);
    ExpectAll("not seen", 0, 15);
    // Nothing of the attempt of 25 stands under the abort before 35.
    Expect("from the next", 33, 2, 0);
    ExpectAll("from the next", 2, 13);
    Expect("around", 33, 0, 3);
    ExpectAll("around", 0, 15);
    Expect("outer accepts", 53, 5, 0);
    ExpectAll("outer accepts", 5, 10);
    Expect("outer rejects", 53, 0, 5);
    ExpectAll("outer rejects", 0, 15);
    // The latest attempt of each stands under no abort yet.
    Expect("outside", 33, 2, 0);
    ExpectAll("outside", 2, 13);
    Expect("then accepts", 53, 4, 0);
    ExpectAll("then accepts", 4, 11);
    // An attempt that finds `q` false has nothing more to wait for.
    Expect("needs two", 33, 3, 0);
    Expect("needs two", 95, 7, 0);
    ExpectAll("needs two", 15, 0);
    // The attempts of 5 through 35 each need, at 53, one that began under the
    // abort by then. One later is over where neither `r` nor `q` is true.
    Expect("shared", 53, 0, 4);
    Expect("shared", 115, 8, 0);
    Expect("shared", 145, 3, 0);
    ExpectAll("shared", 11, 4);
    Expect("until", 33, 3, 0);
    // Each attempt still waits for the next tick where the abort ends the rest.
    Expect("beside", 95, 0, 10);
    ExpectAll("beside", 0, 15);
    ExpectAll("asked nothing", 0, 12);
    $display("All checks passed");
    $finish;
  end
endmodule
