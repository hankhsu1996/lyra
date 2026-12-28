// A module holding N conditional generate constructs whose two alternatives
// share a label, N the source leaves unnamed, and N procedures, each opening a
// block inside its body that declares a static of its own (LRM 27.5, 27.6,
// 6.21, 9.3.1). Each step adds one of each. Which alternatives make up a
// construct, which of them a label counts first, and which procedure lists a
// block as its own are each a question about one construct or one block, so
// the work each kind of read does follows N. A chosen block's class is
// declared apart from the module's, in a file of its own on the C++ path.
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked, llvm.entries walked, cpp.entries walked
// @each-adds: bytes, files 1 along cpp, mir.callables 8, mir.classes 2, mir.constants 17,
// @each-adds: mir.constructors 2, mir.fields 11, mir.statements 60,
// @each-adds: mir.types 5, lir.classes 2, lir.constants 17,
// @each-adds: mir.static data 4,
// @each-adds: lir.definitions 2, lir.functions 18, lir.members 11, lir.types 5
module Top #(parameter int N = 4);
  logic [7:0] [[q{i}|, ]];

[[  if (N > {i}) begin : g{i}
    logic [7:0] s = 8'd{i};
  end else begin : g{i}
    logic [7:0] t = 8'd0;
  end
]]
[[  if (N < 0) begin
    logic [7:0] u;
  end
]]
[[  initial begin
    begin : b{i}
      static logic [7:0] kept = 8'd1;
      q{i} = kept + g{i}.s;
    end
  end
]]
  initial begin
    #1;
[[    if (q{i} != 8'd{i} + 8'd1) $fatal(1, "a block's static or a chosen alternative was lost");
]]
  end
endmodule
