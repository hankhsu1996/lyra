// A force overrides every driver of its target until its release (LRM 10.6.2),
// and what is assigned from the target follows the value it then shows, as it
// follows any other change (LRM 10.3.2, 9.2.2.2.1). That holds where the
// assignment reading the target reads the same inputs as the one driving it,
// for a variable, a net and some bits of a net, whether the force comes while
// the inputs change, while they do not, from a static initializer before any
// procedure runs (LRM 6.8), and in one of several instances alone. Released, a
// target a continuous assignment drives shows what its driver gives, and one a
// procedure assigns keeps its value until the procedure assigns it again.
module Work (
    input logic a, b,
    output logic x, y, last,
    output wire [3:0] v,
    output logic seen
);
  assign x = a & b;
  assign y = x | (a & b);
  assign v = {4{x}} ^ {a, b, a, b};
  assign seen = v[0] & a & b;
  always_comb last = y & a & b;
endmodule

module Top;
  logic a = 0, b = 0;
  logic x, y, last, seen;
  wire [3:0] v;
  Work u (.*);

  logic c = 1, d = 1;
  logic [1:0] px, py, pl, ps;
  wire [3:0] pv [2];
  for (genvar i = 0; i < 2; i++) begin : g
    Work w (c, d, px[i], py[i], pl[i], pv[i], ps[i]);
  end

  function automatic int before_any_procedure();
    force g[1].w.x = 0;
    return 1;
  endfunction
  int made = before_any_procedure();

  task automatic check(
      string at, logic ex, logic ey, logic el, logic [3:0] ev, logic es);
    if (x !== ex || y !== ey || last !== el || v !== ev || seen !== es)
      $fatal(1, "%s: x=%b y=%b last=%b v=%b seen=%b", at, x, y, last, v, seen);
  endtask

  task automatic check_pair(
      string at, logic [1:0] ex, logic [3:0] ev0, logic [3:0] ev1);
    if (px !== ex || py !== {2{c & d}} || pl !== {2{c & d}} ||
        pv[0] !== ev0 || pv[1] !== ev1)
      $fatal(1, "%s: x=%b y=%b last=%b v=%b %b",
             at, px, py, pl, pv[0], pv[1]);
  endtask

  initial begin
    #1 check("both low", 0, 0, 0, 4'b0000, 0);
    a = 1; b = 1;
    #1 check("both high", 1, 1, 1, 4'b0000, 0);

    // A variable, while its inputs stand still, and then as they change.
    force u.x = 0;
    #1 check("x forced low", 0, 1, 1, 4'b1111, 1);
    b = 0;
    #1 check("b low under the force", 0, 0, 0, 4'b1010, 0);
    force u.x = 1;
    #1 check("x forced high", 1, 1, 0, 4'b0101, 0);
    release u.x;
    #1 check("x released", 0, 0, 0, 4'b1010, 0);

    // Inputs and force in one execution, so what follows them is still to run.
    b = 1;
    force u.x = 0;
    #1 check("x forced as b rose", 0, 1, 1, 4'b1111, 1);
    release u.x;
    #1 check("x released onto high", 1, 1, 1, 4'b0000, 0);

    // One a procedure assigns.
    force u.last = 0;
    #1 check("last forced", 1, 1, 0, 4'b0000, 0);
    release u.last;
    #1 check("last released", 1, 1, 0, 4'b0000, 0);
    b = 0;
    #1 b = 1;
    #1 check("last assigned again", 1, 1, 1, 4'b0000, 0);

    // One bit of a net, then the whole of it.
    force u.v[0] = 1;
    #1 check("bit 0 forced", 1, 1, 1, 4'b0001, 1);
    a = 0;
    #1 check("a low under the force", 0, 0, 0, 4'b0101, 0);
    a = 1;
    #1 check("a high under the force", 1, 1, 1, 4'b0001, 1);
    release u.v[0];
    #1 check("bit 0 released", 1, 1, 1, 4'b0000, 0);
    force u.v = 4'b1001;
    #1 check("v forced", 1, 1, 1, 4'b1001, 1);
    release u.v;
    #1 check("v released", 1, 1, 1, 4'b0000, 0);

    // The one instance forced before anything ran.
    check_pair("forced from the start", 2'b01, 4'b0000, 4'b1111);
    c = 0;
    #1 c = 1;
    #1 check_pair("inputs changed", 2'b01, 4'b0000, 4'b1111);
    release g[1].w.x;
    #1 check_pair("released", 2'b11, 4'b0000, 4'b0000);
    $display("All checks passed");
  end
endmodule
