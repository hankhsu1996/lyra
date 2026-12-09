// @rejected:
//
// An ordering method changes the array it is called on (LRM 7.12.2), and the
// left-hand side of an assignment shall be a variable (LRM 10.4). A parameter
// is a constant (LRM 6.20), so a conforming tool rejects this program.
module Top;
  localparam int Weights[3] = '{3, 1, 2};

  initial begin
    Weights.sort();
    $display("the program the standard rejects ran");
  end
endmodule
