// @rejected:
//
// A `ref static` formal is passed only variables with static lifetime and may
// be used where an automatic variable may not (LRM 13.5.2), and it is declared
// in an automatic subroutine. The past value of an automatic variable is its
// current value (LRM 16.5.1), and the standard does not say whether a sampled
// value function reads such a formal as the variable the call passes or as an
// automatic. Lyra refuses every sampled value function on one.
module Top;
  logic clk = 0;
  logic [3:0] c = 0;

  default clocking @(posedge clk);
  endclocking

  function automatic logic [3:0] past_of(ref static logic [3:0] v);
    return $past(v);
  endfunction

  function automatic logic [3:0] sampled_of(ref static logic [3:0] v);
    return $sampled(v);
  endfunction

  always @(posedge clk) begin
    c <= c + 1;
    $display("%0d", past_of(c));
    $display("%0d", sampled_of(c));
  end

  always #1 clk = ~clk;
  initial #10 $finish;

  final $display("the program the standard does not settle ran");
endmodule
