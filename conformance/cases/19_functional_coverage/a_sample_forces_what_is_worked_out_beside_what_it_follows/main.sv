// A covergroup is sampled when its clocking event occurs (LRM 19.3), and a
// coverpoint's expression may call a function (LRM 19.5), which here forces a
// value (LRM 10.6.2) worked out from the same inputs as the one whose change
// the covergroup is sampled at. The force stands until its release, whichever
// of the two the design works out first, and whether the covergroup is made by
// a procedure or by a static initializer before any procedure runs (LRM 6.8).
module Work (input logic a, b, output logic x, y, z);
  assign x = a & b;
  assign y = x | (a & b);
  assign z = y & x & a & b;
endmodule

module Top;
  logic a = 0, b = 0;
  logic x, y, z;
  logic ex, ey, ez;
  int samples = 0;
  int early_samples = 0;
  Work late (a, b, x, y, z);
  Work early (a, b, ex, ey, ez);

  function automatic int force_late();
    samples++;
    force late.z = 0;
    return 1;
  endfunction

  function automatic int force_early();
    early_samples++;
    force early.z = 0;
    return 1;
  endfunction

  covergroup of_y @(late.y);
    coverpoint force_late();
  endgroup
  of_y made_late;

  covergroup of_early_y @(early.y);
    coverpoint force_early();
  endgroup
  of_early_y made_early = new;

  task automatic check(string at, logic all, logic forced);
    if (x !== all || y !== all || z !== forced)
      $fatal(1, "%s: x=%b y=%b z=%b", at, x, y, z);
    if (ex !== all || ey !== all || ez !== forced)
      $fatal(1, "%s, made early: x=%b y=%b z=%b", at, ex, ey, ez);
  endtask

  initial begin
    #1 made_late = new;
    #1 a = 1; b = 1;
    #1 check("sampled at the rise", 1, 0);
    release late.z;
    release early.z;
    #1 check("released", 1, 1);
    a = 0;
    #1 check("sampled at the fall", 0, 0);
    release late.z;
    release early.z;
    a = 1;
    #1 check("sampled at the second rise", 1, 0);
    if (samples !== 3) $fatal(1, "sampled %0d times, expected 3", samples);
    if (early_samples < 3)
      $fatal(1, "made early, sampled %0d times", early_samples);
    $display("All checks passed");
  end
endmodule
