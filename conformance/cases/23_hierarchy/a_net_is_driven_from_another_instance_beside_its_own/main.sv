// A net a module drives and passes to an `inout` port is one simulated net with
// what the port is connected to (LRM 23.3.3.7), so its value is what every
// driver on either side resolves to (LRM 6.6.1), and an assignment of the
// module follows that value and not the one its own driver gives. That holds
// where the assignment reads the inputs of the module's own driver as well,
// and in the instance alone whose net another drives.
module Other (inout wire w, input logic on);
  assign w = on ? 1'b1 : 1'bz;
endmodule

module Work (input logic a, b, inout wire w, output logic high, output wire copy);
  assign w = (a & b) ? 1'bz : 1'b0;
  assign high = (w === 1'b1) && (a | b);
  assign copy = w & a & b;
endmodule

module Top;
  logic a = 0, b = 0, on = 0;
  wire shared, alone;
  logic high, high_alone;
  wire copy, copy_alone;
  Work both (a, b, shared, high, copy);
  Other other (shared, on);
  Work one (a, b, alone, high_alone, copy_alone);

  task automatic check(string at, logic ew, logic eh, logic ec);
    if (shared !== ew || high !== eh || copy !== ec)
      $fatal(1, "%s: w=%b high=%b copy=%b", at, shared, high, copy);
    if (high_alone !== 0 || copy_alone !== ((a & b) ? 1'bx : 1'b0))
      $fatal(1, "%s: undriven by another, high=%b copy=%b",
             at, high_alone, copy_alone);
  endtask

  initial begin
    #1 check("nothing on", 1'b0, 0, 1'b0);
    a = 1; b = 1;
    #1 check("nobody drives", 1'bz, 0, 1'bx);
    on = 1;
    #1 check("the other drives", 1'b1, 1, 1'b1);
    on = 0;
    #1 check("the other lets go", 1'bz, 0, 1'bx);
    on = 1; b = 0;
    #1 check("both drive", 1'bx, 0, 1'b0);
    b = 1;
    #1 check("the other alone again", 1'b1, 1, 1'b1);
    $display("All checks passed");
  end
endmodule
