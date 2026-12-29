module Whole (
    ref int v
);
endmodule

module Part (.p(v[3:0]));
  ref logic [7:0] v;
endmodule

module Top;
  int whole;
  int list[4];
  struct {
    int a;
    int b;
  } pair;
  logic [3:0] vector;

  Whole of_a_variable (whole);
  Whole of_an_element (list[2]);  // refused: a 'ref' port connected to an element or a member of a variable is not yet supported
  Whole of_a_member (pair.b);  // refused: a 'ref' port connected to an element or a member of a variable is not yet supported
endmodule
