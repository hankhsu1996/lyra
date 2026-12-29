checker Quiet (
    logic a
);
endchecker

module Top;
  logic a;
  Quiet in_the_module (a);  // refused: a checker instantiation is not yet supported
  initial Quiet in_a_procedure (a);  // refused: a checker instantiation is not yet supported
endmodule
