// The standard leaves the order of the processes one change wakes open
// (LRM 4.7). Where none also reads what another process computes, Lyra runs the
// `always` procedures under one same control -- `@*`, `@(v)`, one edge of `v` --
// in the order they are written, and ahead of a procedure that reached that
// control only as it ran, as the `initial` one on `x` does.
//
// Which goes first of two under different controls is no choice Lyra keeps, so
// what each kind noted is checked apart. The same holds of a variable wider than
// a bit, whose edge is one of its least significant bit (LRM 9.4.2).
module Top;
  typedef int order_t[$];
  logic x = 0;
  logic y = 0;
  logic [7:0] z = 0;
  order_t changes;
  order_t rises;
  order_t edges;

  // Called rather than written in each procedure, so no `@*` procedure's
  // statement names a queue, and none waits for one (LRM 9.4.2.2).
  function automatic void note_change(int id);
    changes.push_back(id);
  endfunction
  function automatic void note_rise(int id);
    rises.push_back(id);
  endfunction
  function automatic void note_edge(int id);
    edges.push_back(id);
  endfunction

  always @(x) if (x) note_change(1);
  initial begin
    @(x);
    note_change(2);
  end
  always @(x) if (x) note_change(3);

  always @* if (y) note_change(4);
  always @(posedge y) note_rise(5);
  always @(edge y) note_edge(6);
  always @* if (y) note_change(7);
  always @(posedge y) note_rise(8);
  always @(edge y) note_edge(9);

  always @(z) note_change(10);
  always @(posedge z) note_rise(11);
  always @(edge z) note_edge(12);
  always @(z) note_change(13);
  always @(posedge z) note_rise(14);
  always @(edge z) note_edge(15);

  initial begin
    #1 x = 1;
    #1 y = 1;
    #1 z = 8'h81;
  end

  function automatic void check(string what, order_t ran, order_t expected);
    if (ran != expected)
      $fatal(1, "the processes woken by %s ran as %p, expected %p", what, ran,
             expected);
  endfunction

  final begin
    check("a change", changes, '{1, 3, 2, 4, 7, 10, 13});
    check("a rising edge", rises, '{5, 8, 11, 14});
    check("either edge", edges, '{6, 9, 12, 15});
    $display("All checks passed");
  end
endmodule
