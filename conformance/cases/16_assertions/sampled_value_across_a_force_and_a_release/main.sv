// A sampled value is the value a variable or a net showed in the Preponed
// region of the time slot (LRM 16.5.1), however it comes to show another value
// in the slot. A force makes what a continuous assignment drives show the
// forced value at once, and a release makes it show what the assignment drives
// again (LRM 10.6.2); neither changes what it showed when the slot began. A
// force coming after a release in the same slot holds from then on.
//
// The variable `seen` and the net `shown` are each driven with the whole of a
// child's `count`, and the port `g.p` is connected to `joined`, which a third
// child drives, so the two are one net (LRM 23.3.3.7) of which only the port is
// read. The port `g.v`, of the variable kind, is driven with the whole of the
// variable `held`, which each step sets as it sets every `count`. Each step
// below changes what `count` holds and what is shown in one slot, then reads
// the sampled values in that slot and in the next, and what each shows in the
// slot of a release and of a force after it. The reads come after every change
// of their slot, through a delay of zero, so they read the same whichever order
// the other events of the slot run in.
module Child (
    output logic [3:0] q
);
  logic [3:0] count = 3;
  assign q = count;
endmodule

module Leaf (
    input wire [3:0] p,
    input var logic [3:0] v
);
endmodule

module Top;
  logic [3:0] seen;
  wire [3:0] shown;
  wire [3:0] joined;
  logic [3:0] held = 3;
  Child c (.q(seen));
  Child d (.q(shown));
  Child e (.q(joined));
  Leaf g (
      .p(joined),
      .v(held)
  );

  logic [3:0] forced[4], after_force[4], released[4], after_release[4];
  logic [3:0] reforced[4], after_reforce[4];
  logic [3:0] shown_released[4], shown_reforced[4];
  logic [3:0] forced_count, released_count;
  string names[4] = '{"seen", "shown", "g.p", "g.v"};

  task automatic sample(output logic [3:0] into[4]);
    into[0] = $sampled(seen);
    into[1] = $sampled(shown);
    into[2] = $sampled(g.p);
    into[3] = $sampled(g.v);
  endtask

  task automatic show(output logic [3:0] into[4]);
    into[0] = seen;
    into[1] = shown;
    into[2] = g.p;
    into[3] = g.v;
  endtask

  initial begin
    #10;
    c.count = 4;
    d.count = 4;
    e.count = 4;
    held = 4;
    force seen = 9;
    force shown = 9;
    force g.p = 9;
    force g.v = 9;
    #0;
    sample(forced);
    forced_count = $sampled(c.count);
    #10;
    sample(after_force);
    c.count = 7;
    d.count = 7;
    e.count = 7;
    held = 7;
    release seen;
    release shown;
    release g.p;
    release g.v;
    #0;
    sample(released);
    show(shown_released);
    released_count = $sampled(c.count);
    #10;
    sample(after_release);
    force seen = 5;
    force shown = 5;
    force g.p = 5;
    force g.v = 5;
    release seen;
    release shown;
    release g.p;
    release g.v;
    force seen = 6;
    force shown = 6;
    force g.p = 6;
    force g.v = 6;
    #0;
    sample(reforced);
    show(shown_reforced);
    #10;
    sample(after_reforce);
  end

  final begin
    if (forced_count !== 3)
      $fatal(1, "count written in the force's slot sampled as %0d, expected 3", forced_count);
    if (released_count !== 4)
      $fatal(1, "count written in the release's slot sampled as %0d, expected 4",
             released_count);
    foreach (names[i]) begin
      if (forced[i] !== 3)
        $fatal(1, "%s forced in its slot sampled as %0d, expected 3", names[i], forced[i]);
      if (after_force[i] !== 9)
        $fatal(1, "%s sampled as %0d the slot after the force, expected 9", names[i],
               after_force[i]);
      if (released[i] !== 9)
        $fatal(1, "%s released in its slot sampled as %0d, expected 9", names[i],
               released[i]);
      if (shown_released[i] !== 7)
        $fatal(1, "%s showed %0d in the slot of its release, expected 7", names[i],
               shown_released[i]);
      if (after_release[i] !== 7)
        $fatal(1, "%s sampled as %0d the slot after the release, expected 7", names[i],
               after_release[i]);
      if (reforced[i] !== 7)
        $fatal(1, "%s forced again in its slot sampled as %0d, expected 7", names[i],
               reforced[i]);
      if (shown_reforced[i] !== 6)
        $fatal(1, "%s showed %0d in the slot it was forced again, expected 6", names[i],
               shown_reforced[i]);
      if (after_reforce[i] !== 6)
        $fatal(1, "%s sampled as %0d the slot after it was forced again, expected 6",
               names[i], after_reforce[i]);
    end
    $display("All checks passed");
  end
endmodule
