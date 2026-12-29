module Child (
    input a,
    output b
);
  assign b = a;
  specify
    specparam tRise = 3;
    (a => b) = 3;  // refused: a module path delay is not yet supported
  endspecify
endmodule

module Top;
  reg a;
  wire b;
  Child child (a, b);
endmodule
