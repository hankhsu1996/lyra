// @reports: error
//
// Unpacking through a `with` range wholly outside a fixed-size array is an
// error, however far outside it lies, and leaves the array as it was (LRM
// 11.4.14.4).
module Top;
  byte pair[2] = '{8'h55, 8'h66};
  logic [63:0] far = 64'h1_0000_0002;

  initial begin
    $display("Ready for the report");
    {>>{pair with [far]}} = 8'h01;
    if (pair[0] !== 8'h55 || pair[1] !== 8'h66) $fatal(1, "pair: %p", pair);
    $display("All checks passed");
  end
endmodule
