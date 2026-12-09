// The standard leaves the order of the processes one change wakes open
// (LRM 4.7). Lyra runs them in the order their waits began, whatever each
// waits for: a change of what an `@*` reads, a change of a value, an edge.
// An `always` procedure whose only wait heads its loop begins that wait as the
// run is built, in the order the procedures are written, and any other
// procedure begins its wait when it reaches it, an `initial` one at time zero:
// here the two `always` procedures on `x` wait before the `initial` one does,
// and the ones on `y` wait in the order they are written, a rising edge and
// either edge between two changes of what is read, and a falling edge, which
// the rise is not, among them.
module Top;
  typedef int order_t[$];
  logic x = 0;
  logic y = 0;
  order_t order;

  // Called rather than written in each procedure, so `order` appears in no
  // `@*` procedure's statement and is no part of what it waits for
  // (LRM 9.4.2.2).
  function automatic void note(int id);
    order.push_back(id);
  endfunction

  always @* if (x) note(1);
  initial begin
    @(x);
    note(2);
  end
  always @(x) if (x) note(3);

  always @* if (y) note(4);
  always @(posedge y) note(5);
  always @(negedge y) note(6);
  always @(edge y) note(7);
  always @* if (y) note(8);

  initial begin
    #1 x = 1;
    #1 y = 1;
  end

  final begin
    if (order != order_t'{1, 3, 2, 4, 5, 7, 8})
      $fatal(1,
             "the woken processes ran as %p, expected '{1, 3, 2, 4, 5, 7, 8}",
             order);
    $display("All checks passed");
  end
endmodule
