// An unpacked array parameter of N elements, each a literal, read whole.
// @each-adds: bytes
module Top #(parameter int N = 4);
  localparam int P[N] = '{[[{i}|, ]]};
  int a[N];

  initial a = P;
endmodule
