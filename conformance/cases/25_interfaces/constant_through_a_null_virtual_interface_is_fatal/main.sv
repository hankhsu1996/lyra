// @reports: error
//
// Reaching a component through a virtual interface that holds null is a fatal
// run-time error (LRM 25.9), and a parameter is a component like any other,
// though the virtual interface's type alone fixes its value. Here no instance
// has the parameters the type names, so the virtual interface can only ever
// hold null.
interface Bus #(
    parameter int W = 8
);
  logic [W-1:0] data;
endinterface

module Top;
  Bus one ();
  virtual Bus #(.W(16)) never_built;
  int seen;

  initial begin
    $display("Ready for the report");
    seen = never_built.W;
    $display("All checks passed");
  end
endmodule
