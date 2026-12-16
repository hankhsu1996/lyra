// An interface declaring N signals, a modport offering each as an input and a
// computed name for each, and a clocking block sampling each (LRM 25.5,
// 25.5.4, 14.3), and a module reading each through the modport and each
// clockvar through the interface instance. Each step adds a signal, two names
// of the view, a clockvar and their uses. What lowering reads to answer a name
// of one of them is that one, so the work each kind of read does follows N.
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked, llvm.entries walked, cpp.entries walked
// @each-adds: bytes, mir.callables 5, mir.constants 5, mir.fields 5,
// @each-adds: mir.statements 33, lir.functions 4, lir.constants 5,
// @each-adds: lir.definitions 1, lir.members 5, mir.static data 3
interface bus(input logic clk);
  logic [7:0] [[d{i}|, ]];
  modport mp([[input d{i}|, ]], [[input .e{i}(d{i} + 8'd1)|, ]]);
  clocking cb @(posedge clk);
    input [[d{i}|, ]];
  endclocking
endinterface

module Reader #(parameter int N = 4) (bus.mp b, output int sum);
  always_comb begin
    sum = 0;
[[    sum += b.d{i} + b.e{i};
]]
  end
endmodule

module Top #(parameter int N = 4);
  logic clk = 0;
  int sum;
  bus link(clk);
  Reader #(N) reader(link, sum);

  initial begin
[[    link.d{i} = 8'd1;
]]
    #1 clk = 1;
    #1;
    if (sum != 3 * N) $fatal(1, "a name of the view read the wrong signal");
[[    if (link.cb.d{i} != 8'd1) $fatal(1, "a clockvar sampled the wrong signal");
]]
  end
endmodule
