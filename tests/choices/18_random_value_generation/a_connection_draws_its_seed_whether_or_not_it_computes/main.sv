// Every module instance's initialization generator is seeded alike, and each
// static process an instance creates -- a continuous assignment and the
// assignment a port connection implies among them (LRM 4.9.6, Annex P) --
// takes its seed from it, advancing it (LRM 18.14.1). So what a later process
// draws follows how many came before it, never how each was carried out. The
// standard leaves which scope's generator seeds a connection's process, and in
// which order a scope's processes are seeded; Lyra seeds a connection from the
// instance that writes it, and its continuous drivers in the order the
// instance's text states them, and draws a seed for a connection that gives
// the whole of a variable unchanged as for one that computes. So two modules
// alike but for whether each assignment and connection computes draw the same
// values in a continuous assignment stated after them.
module Child (
    input var logic [7:0] i,
    output logic [7:0] o
);
  assign o = i;
endmodule

module Shown;
  logic [7:0] a = 8'd1;
  logic [7:0] b;
  logic [7:0] y;
  Child c (
      .i(a),
      .o(y)
  );
  assign b = a;
  int unsigned drawn;
  assign drawn = $urandom ^ 32'(a & 8'd0);
endmodule

module Computed;
  logic [7:0] a = 8'd1;
  logic [7:0] b;
  logic [7:0] y;
  Child c (
      .i(a | 8'd0),
      .o(y)
  );
  assign b = a | 8'd0;
  int unsigned drawn;
  assign drawn = $urandom ^ 32'(a & 8'd0);
endmodule

module Top;
  Shown shown ();
  Computed computed ();

  initial begin
    #1;
    if (shown.b !== 8'd1 || computed.b !== 8'd1 || shown.y !== 8'd1 || computed.y !== 8'd1)
      $fatal(1, "an assignment did not carry its value");
    if (shown.drawn !== computed.drawn)
      $fatal(1, "drew %0h where every assignment gives a whole variable, %0h where each computes",
             shown.drawn, computed.drawn);
    $display("All checks passed");
  end
endmodule
