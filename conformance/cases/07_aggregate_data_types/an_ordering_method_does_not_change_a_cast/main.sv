// @rejected:
//
// An ordering method changes the array it is called on (LRM 7.12.2), and the
// left-hand side of an assignment shall be a variable (LRM 10.4). A cast yields
// a value and is no variable, so a conforming tool rejects this program.
module Top;
  typedef int queue_t[$];
  queue_t source;

  initial begin
    source = '{3, 1, 2};
    queue_t'(source).sort();
    $display("the program the standard rejects ran");
  end
endmodule
