// One module instantiated once per block of a generate loop, each instance
// handed a different value it only reads (LRM 23.10). N is how many instances
// there are.
//
// Each instance is handed a value of its own, so the front end elaborates each
// apart, and each is lowered to HIR on its own and found to come out as the
// one body. Each instance's declarations are worked out once to group it and
// once as it is lowered, and the unit is stated from the first instance alone.
// To compose the design, the build keeps for each instance only what
// constructing it is handed.
// @each-adds: hir.lowerings 1, hir.declarations 2, hir.members read,
// @each-adds: hir.entries walked
// @each-adds: design root.construction records 1
module Leaf #(parameter int K = 0) (input var bit c, output int o);
  always @(posedge c) o <= K;
endmodule

module Top #(parameter int N = 4);
  bit clk;
  int o [N];
  for (genvar i = 0; i < N; i += 1) begin : g
    Leaf #(.K(i)) u (.c(clk), .o(o[i]));
  end
endmodule
