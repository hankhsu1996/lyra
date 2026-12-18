// A continuous assignment of the design is a process sensitive to what its
// expression reads, and its update is an active event (LRM 4.9.1, 4.9.6),
// which waits while the reactive region set runs (LRM 4.5). A program that
// sets a design variable and sets it back before its reactive work is done
// leaves the variable where it was by the time the active set runs.
//
// Whether the assignment is evaluated at each change, scheduling one update
// per change, or once its process runs in the active set, reading the value
// then, the standard does not settle. Lyra evaluates once, when the active set
// runs, as a design process woken by a program's write wakes in the active set
// (LRM 24.3.2), so no target a module's continuous assignment or port
// connection drives sees the pulse, whatever form that assignment takes. A
// later change made in the active set reaches every one as an edge.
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

  bit pulsed = 0;
  pulser p ();

  initial begin
    #2;
    if (pulsed !== 1) $fatal(1, "the program never made its pulse");
    expect_rises(0, "after a pulse made in the reactive set");
    a = 8'd2;
    #1 expect_rises(1, "after a change made in the active set");
    $display("All checks passed");
  end
endmodule

program pulser;
  initial begin
    #1;
    Top.a = 8'd2;
    Top.a = 8'd0;
    Top.pulsed = 1;
    // The run ends with the last program (LRM 24.7), so this one outlasts the
    // checks.
    #5;
  end
endprogram
