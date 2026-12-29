// @rejected:
//
// A blocking assignment within an expression "shall be enclosed in
// parentheses" (LRM 11.3.6). The parentheses here are the ones a delay control
// is written with (LRM 9.4), so the assignment has none and a conforming tool
// rejects this program.
module Top;
  int length;
  int target;

  initial begin
    target = #(length = 1) 2;
    $display("the program the standard rejects ran with %0d", target);
  end
endmodule
