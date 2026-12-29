module Top;
  logic [1:3] memory[1:2];
  logic a, b, c, d, e;
  int status;

  initial $display($bits(memory));
  initial $display($reset_count);  // refused: the system subroutine '$reset_count' is not yet supported
  initial $async$and$array(memory, {a, b, c}, {d, e});  // refused: the system subroutine '$async$and$array' is not yet supported
  initial $showvars;  // refused: the system subroutine '$showvars' is not yet supported
  initial $q_initialize(1, 1, 10, status);
  initial $strobe("%d", status);
  initial $monitor("%d", status);  // refused: the system subroutine '$monitor' is not yet supported
endmodule
