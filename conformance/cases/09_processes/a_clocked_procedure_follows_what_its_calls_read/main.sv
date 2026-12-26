// A clocked procedure executes at every edge its event control names (LRM
// 9.4.2), and a call it makes reads what its function reads then. That is so
// however the call names the function, and for each call by itself: one static
// method called through its class, through an object, and through a class
// extending its own (LRM 8.10, 8.23) is handed the default its formal has only
// by the calls omitting the argument (LRM 13.5.3). It is so wherever the call
// is written: as an operand, as an argument of another call, as a variable's
// initializer (LRM 6.21), in a function the procedure calls, and through a
// virtual interface, which may come to name another instance (LRM 25.9).
package Source;
  int base = 1;

  function automatic int current(int unused = 0);
    return base;
  endfunction

  class Reader;
    static function int get(int x = base);
      return x;
    endfunction
    static function int get_called(int x = current());
      return x;
    endfunction
    function int own(int x = base);
      return x;
    endfunction
  endclass

  class Extended extends Reader;
  endclass

  Reader made = new;

  function automatic int in_a_function();
    return Reader::get(0) + made.get();
  endfunction
endpackage

interface Bus;
  int held = 1;
  function automatic int get();
    return held;
  endfunction
endinterface

module Top;
  import Source::*;

  logic clk = 0;
  Reader reader = new;
  Extended extended = new;
  Bus one ();
  Bus two ();
  virtual Bus bus = one;

  function automatic int same(int x);
    return x;
  endfunction

  task automatic give(output int x);
    x = base;
  endtask

  // Each target is a variable of its own, so nothing one procedure does is
  // news to another.
  int by_object, by_call, by_extended, by_function, by_package_object;
  int by_argument, by_nested, by_method, by_bus, by_both_buses, by_task;
  int by_initializer, by_both, by_loop;

  always @(posedge clk) by_object <= Reader::get(0) + reader.get();
  always @(posedge clk) by_call <= Reader::get_called(0) + reader.get_called();
  always_ff @(posedge clk) by_extended <= Extended::get(0) + extended.get();
  always @(posedge clk) by_function <= in_a_function();
  always @(posedge clk) by_package_object <= Reader::get(0) + made.get();
  always @(posedge clk) by_argument <= same(reader.get());
  always @(posedge clk) by_nested <= Reader::get(Reader::get(0) + reader.get());
  always @(posedge clk) by_method <= reader.own();
  always @(posedge clk) by_bus <= bus.get();
  always @(posedge clk) by_both_buses <= two.get() * 0 + bus.get();
  always @(posedge clk) begin
    automatic int x;
    give(x);
    by_task <= x;
  end
  always @(posedge clk) begin
    automatic int x = current();
    by_initializer <= x;
  end
  always @(posedge clk) begin
    automatic int x = Reader::get();
    by_both <= x + Reader::get(0);
  end
  always @(posedge clk) begin
    for (int i = current(); i < 1000; i += 1000) by_loop <= i;
  end

  task automatic Expect(string what, int got, int wanted);
    if (got !== wanted) $fatal(1, "%s was %0d, expected %0d", what, got, wanted);
  endtask

  initial begin
    int on_the_bus;
    two.held = 40;
    for (int cycle = 1; cycle <= 7; cycle++) begin
      if (cycle > 3) base = cycle;
      if (cycle == 4) one.held = 30;
      if (cycle == 6) bus = two;
      on_the_bus = cycle < 4 ? 1 : cycle < 6 ? 30 : 40;
      #1 clk = 1;
      #1 clk = 0;
      Expect("a method through its class and an object", by_object, base);
      Expect("a default calling a function", by_call, base);
      Expect("a method through an extending class", by_extended, base);
      Expect("the calls of a function", by_function, base);
      Expect("a method through a package's object", by_package_object, base);
      Expect("an argument", by_argument, base);
      Expect("an argument of the same method", by_nested, base);
      Expect("a method of the object's own", by_method, base);
      Expect("a function through a virtual interface", by_bus, on_the_bus);
      Expect("a function through both", by_both_buses, on_the_bus);
      Expect("a task", by_task, base);
      Expect("an initializer", by_initializer, base);
      Expect("an initializer and an operand", by_both, base);
      Expect("a loop variable's initializer", by_loop, base);
    end
    $display("All checks passed");
  end
endmodule
