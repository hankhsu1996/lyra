// @reports: error
//
// Using a virtual interface that holds null is a fatal run-time error (LRM
// 25.9). The standard does not settle whether a variable's initializer may use
// a component through one, since LRM 25.9 allows that in procedural statements
// and LRM 10.5 calls an initializer a special case of procedural assignment.
// Lyra runs the text with the meaning it has in a procedure, so a handle that
// holds null as the initializer is reached is that error there too. The
// initializer written ahead of it is evaluated first and says the case is ready.
interface Bus;
  import "DPI-C" function int add(input int a, input int b);
endinterface

module Top;
  function automatic bit say_ready();
    $display("Ready for the report");
    return 1;
  endfunction

  virtual Bus held;
  bit ready = say_ready();
  int sum = held.add(3, 4);

  initial $display("All checks passed");
endmodule
