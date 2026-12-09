// @rejected:
//
// Each queue method leaves the queue variable holding what an assignment to it
// would (LRM 7.10.4), and the left-hand side of an assignment shall be a
// variable (LRM 10.4). A conditional expression yields a value and is no
// variable, so a conforming tool rejects this program.
module Top;
  int first[$];
  int second[$];
  bit pick;

  initial begin
    first = '{1};
    second = '{2};
    pick = 1;
    (pick ? first : second).push_back(3);
    $display("the program the standard rejects ran");
  end
endmodule
