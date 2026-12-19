// A continuous assignment of the design, a port connection among them,
// updates its target as an active event (LRM 4.9.1, 4.9.6), and once the
// reactive region set has begun it drains before the active set runs again
// (LRM 4.5). So what a program writes of a design variable reaches no target
// that a module's continuous assignment or port connection drives until the
// program's reactive work is done, whatever form the assignment takes, and
// reaches every one of them once the active set runs.
module In (
    input var logic [7:0] iv,
    input wire [7:0] in_net
);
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

  bit checked = 0;
  writer w ();

  final begin
    if (checked !== 1) $fatal(1, "the program never reached its checks");
    $display("All checks passed");
  end
endmodule

program writer;
  task automatic expect_all(input logic [7:0] want, input string when);
    if (Top.v !== want) $fatal(1, "%s: v was %0d, expected %0d", when, Top.v, want);
    if (Top.n !== want) $fatal(1, "%s: n was %0d, expected %0d", when, Top.n, want);
    if (Top.computed !== want)
      $fatal(1, "%s: computed was %0d, expected %0d", when, Top.computed, want);
    if (Top.i.iv !== want) $fatal(1, "%s: i.iv was %0d, expected %0d", when, Top.i.iv, want);
    if (Top.i.in_net !== want)
      $fatal(1, "%s: i.in_net was %0d, expected %0d", when, Top.i.in_net, want);
    if (Top.y !== want) $fatal(1, "%s: y was %0d, expected %0d", when, Top.y, want);
  endtask

  initial begin
    #1 expect_all(8'd0, "before the write");
    Top.a = 8'd5;
    expect_all(8'd0, "at the write");
    #0 expect_all(8'd0, "after #0, still in the reactive set");
    #1 expect_all(8'd5, "once the active set ran");
    Top.checked = 1;
  end
endprogram
