// `vpi_put_value` with no delay writes the object its handle names (LRM
// 38.34), and nothing else. A port, or the target of a continuous assignment,
// is an object of its own (LRM 10.3, 23.3.3), so a write to it leaves the
// object that drives it alone, however directly the one is assigned from the
// other. A variable written so holds the value until its continuous assignment
// is evaluated again, as after any other write of it (LRM 10.3.2) -- which
// only a change of what drives it does, so a write or a force giving that the
// value it already held leaves the written variable alone -- and a reference
// bound to it before the write reads what the write left there (LRM 13.5.2).
module Child (
    input var int i
);
endmodule

module Top;
  import "DPI-C" context function int put(string name, int number);

  int x = 5;
  int b;
  assign b = x;
  Child child (.i(x));

  logic p = 0;
  logic q = 0;
  logic v;
  assign v = p & q;

  int y = 5;
  int held;
  assign held = y;
  int read_held [2];

  int z = 5;
  int first, second;
  assign first = z;
  assign second = first;

  task automatic read_later(const ref int r);
    #2 read_held[0] = r;
    #2 read_held[1] = r;
  endtask

  initial begin
    #1;
    if (put("Top.child.i", 9) !== 0) $fatal(1, "writing child.i was refused");
    if (put("Top.b", 8) !== 0) $fatal(1, "writing b was refused");
    if (x !== 5) $fatal(1, "writing the targets moved their source to %0d", x);
    if (child.i !== 9 || b !== 8)
      $fatal(1, "the written targets were child.i=%0d b=%0d", child.i, b);
    #1;
    x = 6;
    #1;
    if (child.i !== 6 || b !== 6)
      $fatal(1, "after their source changed: child.i=%0d b=%0d", child.i, b);

    // Written again, then forced, and their source changes under the force:
    // the release reestablishes each continuous assignment and evaluates it
    // again (LRM 10.6.2), so each shows what its source holds by then.
    if (put("Top.child.i", 9) !== 0) $fatal(1, "writing child.i was refused");
    if (put("Top.b", 8) !== 0) $fatal(1, "writing b was refused");
    force child.i = 1;
    force b = 1;
    x = 7;
    #1;
    release child.i;
    release b;
    #1;
    if (child.i !== 7 || b !== 7)
      $fatal(1, "after the release: child.i=%0d b=%0d", child.i, b);

    if (put("Top.v", 1) !== 0) $fatal(1, "writing v was refused");
    if (v !== 1'b1) $fatal(1, "the written v was %b", v);
    p = 1;
    #1;
    if (v !== 1'b0)
      $fatal(1, "a variable's continuous assignment, evaluated again, left %b", v);

    fork read_later(held); join_none
    #1;
    if (put("Top.held", 8) !== 0) $fatal(1, "writing held was refused");
    #2 y = 6;
    #2;
    if (read_held[0] !== 8 || read_held[1] !== 6)
      $fatal(1, "a reference bound before the write read %0d then %0d, expected 8 then 6",
             read_held[0], read_held[1]);

    // The end of a chain written, then what it is assigned written and forced
    // the value it already held: neither is a change, so the end keeps what
    // was written into it. A change of the source evaluates both assignments
    // again, and a force of the middle then reaches the end as before.
    if (put("Top.second", 9) !== 0) $fatal(1, "writing second was refused");
    if (put("Top.first", 5) !== 0) $fatal(1, "writing first was refused");
    #1;
    if (second !== 9)
      $fatal(1, "writing first the value it held moved second from 9 to %0d", second);
    force first = 5;
    #1;
    if (second !== 9)
      $fatal(1, "forcing first the value it held moved second from 9 to %0d", second);
    release first;
    #1 z = 6;
    #1;
    if (first !== 6 || second !== 6)
      $fatal(1, "after their source changed: first=%0d second=%0d", first, second);
    force first = 1;
    #1;
    if (second !== 1) $fatal(1, "forcing first left second at %0d", second);
    release first;
    #1;
    if (first !== 6 || second !== 6)
      $fatal(1, "after the release: first=%0d second=%0d", first, second);
    $display("All checks passed");
  end
endmodule
