// @rejected:
//
// Each queue method leaves the queue variable holding what an assignment to it
// would (LRM 7.10.4), and the left-hand side of an assignment shall be a
// variable (LRM 10.4). What a function returns is not one, so a conforming tool
// rejects this program.
module Top;
  typedef int queue_t[$];
  queue_t source;

  function automatic queue_t made();
    return source;
  endfunction

  initial begin
    source = '{1, 2};
    void'(made().pop_front());
    $display("the program the standard rejects ran");
  end
endmodule
