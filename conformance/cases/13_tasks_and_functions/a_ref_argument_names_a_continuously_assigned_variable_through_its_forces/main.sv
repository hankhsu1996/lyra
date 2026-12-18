// An argument passed by reference names the actual for as long as the call
// runs (LRM 13.5.2), and a variable a continuous assignment drives is an object
// of its own, which a force overrides and a release gives the assignment's
// value again (LRM 10.3.2, 10.6.2). So a formal bound to such a variable reads
// what that variable holds at each moment: the forced value while it is
// forced, and what the assignment gives it before and after. That holds
// whether the call began before the force or during it, through a formal
// handed on to a second call, for a variable assigned another such variable
// and forced in either place, for an input port declared `var`, for a wait
// begun through the formal during a force, and for a covergroup's `ref`
// argument (LRM 19.3). The source keeps its own value throughout.
module Child (
    input var int i
);
endmodule

module Top;
  typedef int pair_t[2];
  typedef int trio_t[3];

  int x_early = 5, x_mid = 5, x_passed = 5, x_chain = 5, x_port = 5;
  int x_waiting = 5, x_sampled = 5;
  int early, mid, passed, chain_b, chain_c, waiting, sampled;
  assign early = x_early;
  assign mid = x_mid;
  assign passed = x_passed;
  assign chain_b = x_chain;
  assign chain_c = chain_b;
  assign waiting = x_waiting;
  assign sampled = x_sampled;
  Child child (.i(x_port));

  trio_t read_early;
  task automatic read_early_bound(const ref int r);
    #2 read_early[0] = r;
    #2 read_early[1] = r;
    #2 read_early[2] = r;
  endtask

  trio_t read_mid;
  task automatic read_mid_bound(const ref int r);
    read_mid[0] = r;
    #2 read_mid[1] = r;
    #2 read_mid[2] = r;
  endtask

  pair_t read_passed;
  task automatic read_passed_on(const ref int r);
    #2 read_passed[0] = r;
    #2 read_passed[1] = r;
  endtask
  task automatic pass_on(const ref int r);
    read_passed_on(r);
  endtask

  trio_t read_chain;
  task automatic read_chain_end(const ref int r);
    #2 read_chain[0] = r;
    #2 read_chain[1] = r;
    #2 read_chain[2] = r;
  endtask

  pair_t read_port;
  task automatic read_port_bound(const ref int r);
    #2 read_port[0] = r;
    #2 read_port[1] = r;
  endtask

  int wakes = 0;
  int woke_with = 0;
  task automatic wait_through(const ref int r);
    #2 @(r) begin
      wakes++;
      woke_with = r;
    end
  endtask

  covergroup cg (ref int r);
    cp: coverpoint r { bins forced = {99}; }
  endgroup
  cg coverage;

  initial begin
    // Bound before a force, read during it, after its release, and once the
    // source has changed.
    #1 fork read_early_bound(early); join_none
    #1 force early = 99;
    #2 release early;
    #2 x_early = 6;
    #2;
    if (read_early != trio_t'{99, 5, 6})
      $fatal(1, "a formal bound before a force read %p, expected '{99, 5, 6}",
             read_early);
    if (x_early !== 6 || early !== 6)
      $fatal(1, "the source and its target: %0d %0d, expected 6 6", x_early, early);

    // Bound during a force, read then, after its release, and once the source
    // has changed.
    force mid = 98;
    #1 fork read_mid_bound(mid); join_none
    #1 release mid;
    #2 x_mid = 7;
    #2;
    if (read_mid != trio_t'{98, 5, 7})
      $fatal(1, "a formal bound during a force read %p, expected '{98, 5, 7}",
             read_mid);

    // Handed on to a second call.
    fork pass_on(passed); join_none
    #1 force passed = 97;
    #2 release passed;
    #2;
    if (read_passed != pair_t'{97, 5})
      $fatal(1, "a formal handed on read %p, expected '{97, 5}", read_passed);

    // A variable assigned another such variable, forced in either place.
    fork read_chain_end(chain_c); join_none
    #1 force chain_b = 96;
    #2 force chain_c = 95;
    #2 release chain_c;
    #2;
    if (read_chain != trio_t'{96, 95, 96})
      $fatal(1, "a formal bound to the end of a chain read %p, expected '{96, 95, 96}",
             read_chain);
    release chain_b;
    #1;
    if (chain_c !== 5 || x_chain !== 5)
      $fatal(1, "the chain after its release: %0d %0d, expected 5 5", x_chain,
             chain_c);

    // An input port declared `var`.
    fork read_port_bound(child.i); join_none
    #1 force child.i = 94;
    #2 release child.i;
    #2;
    if (read_port != pair_t'{94, 5} || x_port !== 5)
      $fatal(1, "a formal bound to a port read %p with its source %0d, expected '{94, 5}",
             read_port, x_port);

    // A wait begun through the formal during a force wakes on a change of the
    // forced value, not on one of the source.
    fork wait_through(waiting); join_none
    #1 force waiting = 90;
    #2 x_waiting = 6;
    #1;
    if (wakes !== 0) $fatal(1, "a change of the source woke a wait on a forced variable");
    force waiting = 89;
    #1;
    if (wakes !== 1 || woke_with !== 89)
      $fatal(1, "the wait woke %0d times with %0d, expected once with 89", wakes,
             woke_with);
    release waiting;

    // A covergroup's `ref` argument samples the forced value.
    coverage = new(sampled);
    #1 force sampled = 99;
    #1 coverage.sample();
    release sampled;
    #1;
    if (coverage.get_inst_coverage() != 100.0)
      $fatal(1, "the covergroup sampled no forced value: %0f",
             coverage.get_inst_coverage());

    $display("All checks passed");
  end
endmodule
