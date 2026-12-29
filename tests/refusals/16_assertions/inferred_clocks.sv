module Top;
  bit clk, a;

  always @(posedge clk) assert (a) else $display("%0d", $past(a));
  always @(posedge clk) assert #0 (a) else $display("%0d", $past(a, , , @(posedge clk)));
  always @(posedge clk) assert #0 (a) else $display("%0d", $past(a));  // refused: inferring the clocking event of '$past' here is not yet supported
  always @(posedge clk) assert final (a) $display("%0d", $rose(a));  // refused: inferring the clocking event of '$rose' here is not yet supported
endmodule
