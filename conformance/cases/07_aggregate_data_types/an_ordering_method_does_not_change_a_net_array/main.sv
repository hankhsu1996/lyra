// @rejected:
//
// An ordering method changes the array it is called on (LRM 7.12.2), and the
// left-hand side of a procedural assignment shall be a variable (LRM 10.4). An
// unpacked array of nets is no variable, so a conforming tool rejects this
// program.
module Top;
  wire [7:0] lanes[4];

  initial begin
    lanes.reverse();
    $display("the program the standard rejects ran");
  end
endmodule
