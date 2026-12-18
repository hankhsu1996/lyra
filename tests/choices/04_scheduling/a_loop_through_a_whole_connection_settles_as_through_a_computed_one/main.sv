// A continuous assignment updates its target with each value its expression
// takes once evaluated (LRM 10.3.2), and a loop of such assignments and
// procedures runs each as what it reads changes until nothing does (LRM 4.9.1).
// Lyra runs an assignment that gives its target the whole of another object,
// unchanged, as it runs one that computes the same value, so a loop settles at
// the same values, going round as many times, whichever form the assignment
// takes and whatever writes the object it reads.
//
// How many times a loop goes round before it settles depends on the order in
// which its processes run, which the standard leaves to the tool (LRM 4.7).
module Top;
  logic [7:0] in = 8'd0;

  // The object is written by a continuous assignment.
  logic [7:0] s, t, y;
  int rounds = 0;
  assign s = in | (y << 1);
  assign t = s;
  always @(t) begin
    y = t & 8'h0F;
    rounds++;
  end

  // The same loop, with the assignment computing its value.
  logic [7:0] sc, tc, yc;
  int rounds_c = 0;
  assign sc = in | (yc << 1);
  assign tc = sc ^ 8'h00;
  always @(tc) begin
    yc = tc & 8'h0F;
    rounds_c++;
  end

  // The same loop, with the object itself given the whole of another.
  logic [7:0] sw_from, sw, tw, yw;
  int rounds_w = 0;
  assign sw_from = in | (yw << 1);
  assign sw = sw_from;
  assign tw = sw;
  always @(tw) begin
    yw = tw & 8'h0F;
    rounds_w++;
  end

  // The same loop, with the object written by a procedure.
  logic [7:0] sp, tp, yp;
  int rounds_p = 0;
  always_comb sp = in | (yp << 1);
  assign tp = sp;
  always @(tp) begin
    yp = tp & 8'h0F;
    rounds_p++;
  end

  initial begin
    #1;
    rounds = 0;
    rounds_c = 0;
    rounds_p = 0;
    rounds_w = 0;
    in = 8'd1;
    #1;
    if (t !== 8'd31 || tc !== 8'd31 || tw !== 8'd31 || tp !== 8'd31)
      $fatal(1, "the loops settled at t=%0d tc=%0d tw=%0d tp=%0d, expected 31", t, tc, tw, tp);
    if (rounds_c !== 5) $fatal(1, "the computed loop went round %0d times, expected 5", rounds_c);
    if (rounds !== rounds_c)
      $fatal(1, "the loop went round %0d times and the computed one %0d", rounds, rounds_c);
    if (rounds_w !== rounds_c)
      $fatal(1, "the loop through two connections went round %0d times and the computed one %0d",
             rounds_w, rounds_c);
    if (rounds_p !== rounds_c)
      $fatal(1, "the procedure's loop went round %0d times and the computed one %0d", rounds_p,
             rounds_c);
    $display("All checks passed");
  end
endmodule
