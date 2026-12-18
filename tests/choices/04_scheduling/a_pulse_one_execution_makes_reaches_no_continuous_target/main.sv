// A continuous assignment is a process sensitive to what its expression reads,
// and it updates its target only where the value it computes differs from the
// target's (LRM 10.3.2, 4.9.1). A process that sets a variable and sets it back
// within one execution leaves it where it was once it stops.
//
// Whether the assignment may be evaluated between the two writes, seeing the
// pulse, or only once the writer stops, the standard does not settle (LRM 4.7).
// Lyra runs each process to its stop before another runs, so no target a
// module's continuous assignment or port connection drives sees the pulse,
// whatever form that assignment takes. Two `always_comb` procedures that each
// write a default and then their value, and read each other's output through
// such an assignment, therefore settle.
//
// The same holds of two nonblocking updates of one variable in one time slot,
// applied in order before anything they wake runs (LRM 4.6), and of a chain of
// such assignments. A net two continuous assignments drive is resolved again
// as each of them is evaluated (LRM 6.5), and Lyra evaluates an assignment that
// reads the net only after both, so its target sees one change where the net
// sees two. An assignment Lyra evaluates after every process writing what it
// reads computes once a time slot, so neither it nor what it drives sees a
// value it held only between two of those writes.
module In (
    input var logic [7:0] iv,
    input wire [7:0] in_net
);
  int iv_rose = 0;
  int in_net_rose = 0;
  always @(posedge iv[1]) iv_rose++;
  always @(posedge in_net[1]) in_net_rose++;
endmodule

module Out (
    input logic [7:0] x,
    output logic [7:0] o
);
  assign o = x;
endmodule

module Pass (
    input logic [7:0] i,
    output logic [7:0] o
);
  assign o = i;
endmodule

module Top;
  logic [7:0] a = 8'd0;
  logic [7:0] v;
  assign v = a;
  wire [7:0] n;
  assign n = a;
  logic [7:0] computed;
  assign computed = a | 8'd0;
  In i (
      .iv(a),
      .in_net(a)
  );
  logic [7:0] y;
  Out o (
      .x(a),
      .o(y)
  );

  int v_rose = 0;
  int n_rose = 0;
  int computed_rose = 0;
  int y_rose = 0;
  always @(posedge v[1]) v_rose++;
  always @(posedge n[1]) n_rose++;
  always @(posedge computed[1]) computed_rose++;
  always @(posedge y[1]) y_rose++;

  task automatic expect_rises(input int want, input string when);
    if (v_rose !== want) $fatal(1, "%s: v rose %0d times, expected %0d", when, v_rose, want);
    if (n_rose !== want) $fatal(1, "%s: n rose %0d times, expected %0d", when, n_rose, want);
    if (computed_rose !== want)
      $fatal(1, "%s: computed rose %0d times, expected %0d", when, computed_rose, want);
    if (i.iv_rose !== want)
      $fatal(1, "%s: i.iv rose %0d times, expected %0d", when, i.iv_rose, want);
    if (i.in_net_rose !== want)
      $fatal(1, "%s: i.in_net rose %0d times, expected %0d", when, i.in_net_rose, want);
    if (y_rose !== want) $fatal(1, "%s: y rose %0d times, expected %0d", when, y_rose, want);
  endtask

  // Each procedure writes a default and then its value; each reads what the
  // other writes, one of them through a port connection.
  logic [7:0] in = 8'd3;
  logic [7:0] x, x_seen, z;
  Pass p (
      .i(x),
      .o(x_seen)
  );
  always_comb begin
    x = 8'd0;
    x = in + z;
  end
  always_comb begin
    z = 8'd1;
    z = x_seen & 8'd0;
  end

  // A variable two nonblocking assignments update in one time slot.
  logic [7:0] q = 8'd0;
  logic [7:0] q_carried;
  assign q_carried = q;
  int q_carried_rose = 0;
  always @(posedge q_carried[1]) q_carried_rose++;

  // A chain, each link driven by the one before it.
  logic [7:0] link1, link2, link3;
  assign link1 = a;
  assign link2 = link1;
  assign link3 = link2;
  int link3_rose = 0;
  always @(posedge link3[1]) link3_rose++;

  // A net two continuous assignments drive, each changing in one time slot.
  logic drive_high = 1'b1, drive_low = 1'b0;
  wire two_drivers;
  assign two_drivers = drive_high ? 1'b1 : 1'bz;
  assign two_drivers = drive_low ? 1'b0 : 1'bz;
  logic two_drivers_carried;
  assign two_drivers_carried = two_drivers;
  int two_drivers_carried_fell = 0;
  always @(negedge two_drivers_carried) two_drivers_carried_fell++;

  // One continuous assignment whose operands two procedures write; its value
  // is the same before and after both have run.
  logic r = 1'b0;
  logic follows_r, opposes_r;
  always_comb follows_r = r;
  always_comb opposes_r = ~r;
  wire one_driver;
  assign one_driver = follows_r ^ opposes_r;
  logic one_driver_carried;
  assign one_driver_carried = one_driver;
  int one_driver_carried_fell = 0;
  always @(negedge one_driver_carried) one_driver_carried_fell++;

  initial begin
    #1;
    a = 8'd2;
    a = 8'd0;
    q <= 8'd2;
    q <= 8'd0;
    drive_high = 1'b0;
    drive_low = 1'b1;
    r = 1'b1;
    #1 expect_rises(0, "after a pulse made within one execution");
    if (q_carried_rose !== 0)
      $fatal(1, "q_carried rose %0d times after two updates in one slot", q_carried_rose);
    if (link3_rose !== 0) $fatal(1, "link3 rose %0d times after a pulse", link3_rose);
    if (two_drivers !== 1'b0 || two_drivers_carried !== 1'b0 || two_drivers_carried_fell !== 1)
      $fatal(1, "two_drivers %b, carried %b, fell %0d times, expected 0 0 1", two_drivers,
             two_drivers_carried, two_drivers_carried_fell);
    if (one_driver_carried !== 1'b1 || one_driver_carried_fell !== 0)
      $fatal(1, "one_driver_carried %b, fell %0d times, expected 1 0", one_driver_carried,
             one_driver_carried_fell);
    a = 8'd2;
    q <= 8'd2;
    #1 expect_rises(1, "after a change");
    if (q_carried_rose !== 1) $fatal(1, "q_carried rose %0d times, expected 1", q_carried_rose);
    if (link3_rose !== 1) $fatal(1, "link3 rose %0d times, expected 1", link3_rose);
    if (x !== 8'd3 || x_seen !== 8'd3 || z !== 8'd0)
      $fatal(1, "the procedures settled at x=%0d x_seen=%0d z=%0d", x, x_seen, z);
    $display("All checks passed");
  end
endmodule
