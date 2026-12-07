// @reports: error
//
// LRM 8.4 makes a non-static member or a virtual method reached through a
// handle that is null illegal, and does not name a non-virtual method. Lyra
// reads an instance method as acting on the object its handle names, as a
// procedural call does, so a constraint calling one through a null handle
// cannot be evaluated: an error is generated and randomize() fails (LRM
// 18.5.12), leaving every variable as it was, and the run goes on.
module Top;
  class Item;
    function int constant_value();
      return 42;
    endfunction
  endclass

  class Called;
    Item g;
    rand int x;
    constraint c { x == g.constant_value(); }
  endclass

  initial begin
    Called c;
    int answered;
    c = new;
    c.x = 9;
    $display("Ready for the report");
    answered = c.randomize();
    if (answered !== 0) $fatal(1, "randomize answered %0d", answered);
    if (c.x !== 9) $fatal(1, "x became %0d", c.x);
    $display("All checks passed");
  end
endmodule
