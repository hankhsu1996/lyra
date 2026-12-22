// A sampled value of a member reached through a virtual interface is the
// member's own in the instance the handle names (LRM 16.5.1, 25.9): what it
// held in the Preponed region of the time slot, and its default sampled value
// at time 0. The handle is itself read as a sampled value where it is a static
// variable, and as it is now where it is automatic. Each read is made after the
// same time slot has written what it reads, so a read seeing that write is
// wrong.
interface Bus;
  int x = 5;
  logic [3:0] d = 4'd1;
  wire [3:0] w;
  assign w = d;
endinterface

package checks;
  function automatic int sampled_x(virtual Bus v);
    return $sampled(v.x);
  endfunction
endpackage

module Top;
  Bus a();
  Bus b();
  virtual Bus vif = a;
  int wrong = 0;
  int got_x;
  logic [3:0] got_w;

  task automatic sampled_through(
      virtual Bus v, output int x_now, output logic [3:0] w_now);
    x_now = $sampled(v.x);
    w_now = $sampled(v.w);
  endtask

  task automatic expect_values(int x, logic [3:0] w, int expected_x,
                               logic [3:0] expected_w, string where);
    if (x !== expected_x) begin
      $display("%s: x is %0d, expected %0d", where, x, expected_x);
      wrong = wrong + 1;
    end
    if (w !== expected_w) begin
      $display("%s: w is %b, expected %b", where, w, expected_w);
      wrong = wrong + 1;
    end
  endtask

  initial begin
    a.x = 9;
    a.d = 4'd2;
    b.x = 6;
    // At time 0 every read answers the default sampled value: a variable's
    // declared value and a net's type default.
    expect_values($sampled(vif.x), $sampled(vif.w), 5, 4'bxxxx, "time 0, static handle");
    sampled_through(b, got_x, got_w);
    expect_values(got_x, got_w, 5, 4'bxxxx, "time 0, automatic handle");
    if (checks::sampled_x(b) !== 5) wrong = wrong + 1;

    #1;
    a.x = 11;
    a.d = 4'd3;
    b.x = 12;
    expect_values($sampled(vif.x), $sampled(vif.w), 9, 4'd2, "time 1, static handle");
    sampled_through(b, got_x, got_w);
    expect_values(got_x, got_w, 6, 4'd1, "time 1, automatic handle");
    if (checks::sampled_x(b) !== 6) wrong = wrong + 1;

    #1;
    // The handle's own sampled value is still the instance it named before
    // this slot wrote it.
    vif = b;
    expect_values($sampled(vif.x), $sampled(vif.w), 11, 4'd3, "time 2, handle just moved");

    #1;
    expect_values($sampled(vif.x), $sampled(vif.w), 12, 4'd1, "time 3, handle moved");
  end

  final begin
    if (wrong != 0) $fatal(1, "%0d sampled reads through a virtual interface were wrong", wrong);
    $display("All checks passed");
  end
endmodule
