// A reference to a ref port is a reference to the variable the port is connected
// to (LRM 23.3.3.2), and the two need only be of equivalent types, which queues
// of two bounds are (LRM 6.22.2). The bound is that variable's (LRM 7.10.5), so a
// write through the port keeps what the variable admits, whatever bound the port
// was declared with, one level down or two.
module Leaf(ref int queue [$]);
  initial begin
    #1;
    for (int i = 1; i <= 5; i++) queue.push_back(i);
    #2 queue = '{6, 7, 8, 9};
    queue.push_front(5);
  end
endmodule

module Middle(ref int queue [$:3]);
  Leaf leaf(.queue(queue));
endmodule

module Tight(ref int queue [$:1]);
  initial begin
    #1;
    for (int i = 1; i <= 5; i++) queue.push_back(i);
  end
endmodule

module Top;
  int narrow [$:1];
  int through_two [$:1];
  int unlimited [$];

  Leaf leaf(.queue(narrow));
  Middle middle(.queue(through_two));
  Tight tight(.queue(unlimited));

  initial begin
    #2;
    if (narrow.size() !== 2 || narrow[0] !== 1 || narrow[1] !== 2)
      $fatal(1, "a port of no bound left %p, expected 1 and 2", narrow);
    if (through_two.size() !== 2 || through_two[0] !== 1 || through_two[1] !== 2)
      $fatal(1, "a port of a port left %p, expected 1 and 2", through_two);
    if (unlimited.size() !== 5 || unlimited[4] !== 5)
      $fatal(1, "a bounded port left %p in an unbounded queue", unlimited);
    #2;
    if (narrow.size() !== 2 || narrow[0] !== 5 || narrow[1] !== 6)
      $fatal(1, "a whole assignment through a port left %p, expected 5 and 6", narrow);
    if (through_two.size() !== 2 || through_two[0] !== 5 || through_two[1] !== 6)
      $fatal(1, "a whole assignment through two ports left %p, expected 5 and 6",
             through_two);
    $display("All checks passed");
  end
endmodule
