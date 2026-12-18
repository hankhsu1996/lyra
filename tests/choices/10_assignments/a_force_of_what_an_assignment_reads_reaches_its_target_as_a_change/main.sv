// A force of a net takes effect at once, and releasing it gives the net back
// the value of its drivers at once (LRM 10.6.2), so a force and a release in
// one execution make the net rise and fall. A continuous assignment reading the
// net is evaluated as a process of its own once its operand has changed (LRM
// 4.9.1, 10.3.2), which Lyra does once the process forcing it stops, so its
// target sees no change. Released, a variable a continuous assignment drives
// takes that assignment's value again when the assignment is next evaluated
// (LRM 10.6.2), so what a chain of such assignments drives below a forced link
// follows the force and then the release, link by link. A force of one of
// several targets of one source covers that target alone: the others go on
// taking the source's changes, and see none from the force.
module Top;
  logic a = 1'b0;
  wire s;
  assign s = a;
  logic t;
  assign t = s;
  int s_rose = 0, s_fell = 0, t_rose = 0, t_fell = 0;
  always @(posedge s) s_rose++;
  always @(negedge s) s_fell++;
  always @(posedge t) t_rose++;
  always @(negedge t) t_fell++;

  logic [7:0] head = 8'd1;
  logic [7:0] b, c, d;
  assign b = head;
  assign c = b;
  assign d = c;

  // One source a procedure writes, given whole to two variables and a net.
  logic [7:0] src = 8'd1;
  logic [7:0] f0, f1;
  wire [7:0] f2;
  assign f0 = src;
  assign f1 = src;
  assign f2 = src;
  int f_changed[3];
  always @(f0) f_changed[0]++;
  always @(f1) f_changed[1]++;
  always @(f2) f_changed[2]++;

  function automatic logic [7:0] f_value(input int k);
    return k == 0 ? f0 : k == 1 ? f1 : f2;
  endfunction

  task automatic expect_f(input int forced, input logic [7:0] held, input logic [7:0] want,
                          input int changes, input string when);
    for (int k = 0; k < 3; k++) begin
      if (k == forced) begin
        if (f_value(k) !== held) $fatal(1, "%s: f%0d is %0d, expected %0d", when, k, f_value(k), held);
      end else begin
        if (f_value(k) !== want) $fatal(1, "%s: f%0d is %0d, expected %0d", when, k, f_value(k), want);
        if (f_changed[k] !== changes)
          $fatal(1, "%s: f%0d changed %0d times, expected %0d", when, k, f_changed[k], changes);
      end
    end
  endtask

  initial begin
    // Each settles at time zero from its unknown start; count from here.
    #1;
    s_rose = 0;
    s_fell = 0;
    t_rose = 0;
    t_fell = 0;
    force s = 1'b1;
    release s;
    #1;
    if (s_rose !== 1 || s_fell !== 1)
      $fatal(1, "s rose %0d and fell %0d times, expected once each", s_rose, s_fell);
    if (t_rose !== 0 || t_fell !== 0)
      $fatal(1, "t rose %0d and fell %0d times, expected neither", t_rose, t_fell);

    force b = 8'd5;
    #1;
    if (b !== 8'd5 || c !== 8'd5 || d !== 8'd5)
      $fatal(1, "with b forced, b c d are %0d %0d %0d, expected 5 5 5", b, c, d);
    head = 8'd2;
    #1;
    if (b !== 8'd5 || c !== 8'd5 || d !== 8'd5)
      $fatal(1, "with b forced and head 2, b c d are %0d %0d %0d, expected 5 5 5", b, c, d);
    release b;
    #1;
    if (b !== 8'd2 || c !== 8'd2 || d !== 8'd2)
      $fatal(1, "with b released, b c d are %0d %0d %0d, expected 2 2 2", b, c, d);
    head = 8'd3;
    #1;
    if (b !== 8'd3 || c !== 8'd3 || d !== 8'd3)
      $fatal(1, "after head changed, b c d are %0d %0d %0d, expected 3 3 3", b, c, d);

    // Each target of `src` forced in turn.
    f_changed = '{0, 0, 0};
    force f0 = 8'd9;
    #1 expect_f(0, 8'd9, src, 0, "with f0 forced");
    src = src + 1;
    #1 expect_f(0, 8'd9, src, 1, "with f0 forced and src changed");
    release f0;
    #1 if (f0 !== src) $fatal(1, "with f0 released, f0 is %0d, expected %0d", f0, src);
    f_changed = '{0, 0, 0};
    force f1 = 8'd9;
    #1 expect_f(1, 8'd9, src, 0, "with f1 forced");
    src = src + 1;
    #1 expect_f(1, 8'd9, src, 1, "with f1 forced and src changed");
    release f1;
    #1 if (f1 !== src) $fatal(1, "with f1 released, f1 is %0d, expected %0d", f1, src);
    f_changed = '{0, 0, 0};
    force f2 = 8'd9;
    #1 expect_f(2, 8'd9, src, 0, "with f2 forced");
    src = src + 1;
    #1 expect_f(2, 8'd9, src, 1, "with f2 forced and src changed");
    release f2;
    if (f2 !== src) $fatal(1, "with f2 released, f2 is %0d, expected %0d", f2, src);
    $display("All checks passed");
  end
endmodule
