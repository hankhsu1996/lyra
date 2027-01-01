// What `vpi_put_value` writes, forces or releases is followed by every
// assignment reading it (LRM 38.34, 10.3.2), and a value-change callback
// (LRM 38.36.1) may itself force, whatever the design works out from the same
// inputs beside the value named. A callback placed from a static initializer,
// before any procedure runs (LRM 6.8), is called as one placed later is.
module Work (
    input logic a, b,
    output logic x, y, z,
    output wire w
);
  assign x = a & b;
  assign y = x | (a & b);
  assign z = y & x & a & b;
  assign w = x ^ (a & b) ^ a;
endmodule

module Top;
  import "DPI-C" context function int write_to(string name, int number);
  import "DPI-C" context function int force_to(string name, int number);
  import "DPI-C" context function int release_it(string name);
  import "DPI-C" context function int force_at_a_change(
      string watched, string forced);
  import "DPI-C" function int calls();

  logic a = 0, b = 0;
  logic x, y, z, wx, wy, wz, ex, ey, ez;
  wire w, ww, ew;
  Work named (a, b, x, y, z, w);
  Work watched (a, b, wx, wy, wz, ww);
  Work early (a, b, ex, ey, ez, ew);
  int placed = force_at_a_change("Top.early.x", "Top.early.z");

  task automatic check(string at, logic nx, logic ny, logic nz, logic nw);
    if (x !== nx || y !== ny || z !== nz || w !== nw)
      $fatal(1, "%s: x=%b y=%b z=%b w=%b", at, x, y, z, w);
  endtask

  initial begin
    if (placed !== 0) $fatal(1, "placing the first callback failed");
    #1;
    if (force_at_a_change("Top.watched.x", "Top.watched.z") !== 0)
      $fatal(1, "placing the second callback failed");
    a = 1; b = 1;
    #1 check("both high", 1, 1, 1, 1);

    // Each callback forced high at a change what is worked out beside it, so
    // it stays high as the inputs fall.
    a = 0;
    #1 check("a low", 0, 0, 0, 0);
    if (wx !== 0 || wy !== 0 || wz !== 1 || ww !== 0)
      $fatal(1, "watched: x=%b y=%b z=%b w=%b", wx, wy, wz, ww);
    if (ex !== 0 || ey !== 0 || ez !== 1 || ew !== 0)
      $fatal(1, "watched early: x=%b y=%b z=%b w=%b", ex, ey, ez, ew);
    if (calls() < 4) $fatal(1, "the callbacks were called %0d times", calls());

    a = 1;
    #1 check("a high", 1, 1, 1, 1);
    if (write_to("Top.named.x", 0) !== 0) $fatal(1, "writing x was refused");
    #1 check("x written", 0, 1, 0, 0);
    a = 0;
    #1 a = 1;
    #1 check("x assigned again", 1, 1, 1, 1);
    if (force_to("Top.named.y", 0) !== 0) $fatal(1, "forcing y was refused");
    #1 check("y forced", 1, 0, 0, 1);
    b = 0;
    #1 b = 1;
    #1 check("y forced as b moved", 1, 0, 0, 1);
    if (release_it("Top.named.y") !== 0) $fatal(1, "releasing y was refused");
    #1 check("y released", 1, 1, 1, 1);
    $display("All checks passed");
  end
endmodule
