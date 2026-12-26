// @reports: error
//
// Using a virtual interface that holds null is a fatal run-time error (LRM
// 25.9), and calling an import its interface declares is using it (LRM 35.5.4),
// though the foreign function itself needs nothing of an instance.
interface Bus;
  import "DPI-C" function int add(input int a, input int b);
endinterface

module Top;
  virtual Bus held;
  int sum;

  initial begin
    $display("Ready for the report");
    sum = held.add(3, 4);
    $display("All checks passed");
  end
endmodule
