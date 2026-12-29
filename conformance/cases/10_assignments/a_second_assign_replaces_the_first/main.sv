// LRM 10.6.1: an `assign` to a variable that already has an active `assign`
// deassigns the variable first, so the variable follows the newer source alone
// and one `deassign` ends the hold, leaving the value the newer source gave it.
// The rule is each variable's own: where two concatenations share a variable,
// the newer one takes the shared variable, and the variable only the older one
// names goes on following it.
module Top;
  logic [3:0] older = 4'd1, newer = 4'd2;
  logic [3:0] v;

  logic [7:0] left = 8'h12, right = 8'h34;
  logic [3:0] only_left, shared, only_right;

  task automatic expect_v(string when_read, logic [3:0] expected);
    #1;
    if (v !== expected)
      $fatal(1, "%s the variable held %0d, expected %0d", when_read, v, expected);
  endtask

  task automatic expect_parts(string when_read, logic [11:0] expected);
    #1;
    if ({only_left, shared, only_right} !== expected)
      $fatal(1, "%s the variables held %h, expected %h", when_read,
             {only_left, shared, only_right}, expected);
  endtask

  initial begin
    assign v = older;
    expect_v("under the first assign", 4'd1);
    assign v = newer;
    expect_v("under the second assign", 4'd2);
    older = 4'd5;
    expect_v("after the replaced source changed", 4'd2);
    newer = 4'd6;
    expect_v("after the second source changed", 4'd6);

    deassign v;
    expect_v("after one deassign", 4'd6);
    older = 4'd7;
    newer = 4'd8;
    expect_v("after both sources changed past the deassign", 4'd6);
    v = 4'd9;
    expect_v("after a write past the deassign", 4'd9);

    assign {only_left, shared} = left;
    expect_parts("under the first concatenation", 12'h12x);
    assign {shared, only_right} = right;
    expect_parts("under the second concatenation", 12'h134);
    left = 8'h56;
    expect_parts("after the first source changed", 12'h534);
    right = 8'h78;
    expect_parts("after the second source changed", 12'h578);

    deassign {shared, only_right};
    left = 8'h9A;
    right = 8'hBC;
    expect_parts("after a deassign of the second", 12'h978);
    shared = 4'hD;
    expect_parts("after a write of the shared variable", 12'h9D8);
    deassign only_left;
    left = 8'hEF;
    expect_parts("after a deassign of the rest", 12'h9D8);
    $display("All checks passed");
  end
endmodule
