// @rejected:
//
// The expressions of `$past` may be any expression allowed in assertions
// (LRM 16.9.3), and an expression of a concurrent assertion shall not reference
// non-static class properties or methods (LRM 16.6). A value change function
// takes its past value as `$past` describes and may be called in procedural
// code, a method among it, and the standard does not say whether `$past`'s
// restriction comes with that description. Lyra refuses a past or value change
// sampled value of a non-static property or method of an object, however it is
// named.
module Top;
  logic clk = 0;

  class C;
    bit x;

    task changed_of(output bit r);
      r = $changed(x, @(posedge Top.clk));
    endtask
  endclass

  C c = new;
  bit r;

  initial begin
    @(posedge clk);
    c.x = 1;
    @(posedge clk);
    c.changed_of(r);
    $display("%0d", r);
  end

  always #1 clk = ~clk;
  initial #10 $finish;

  final $display("the program the standard does not settle ran");
endmodule
