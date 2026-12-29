// @rejected:
//
// $rose and $fell answer whether the least significant bit of their expression
// changed (LRM 16.9.3). A real has no least significant bit, and the clause
// neither forbids one nor says what a change of it is, so Lyra refuses the
// call.
module Top;
  bit clk;
  real level;

  always @(posedge clk)
    $display("the program the standard does not settle ran with %0d", $rose(level, @(posedge clk)));

  initial begin
    #1 level = 1.0;
    #1 clk = 1;
  end
endmodule
