// A covergroup declaring N coverpoints, each with two bins of its own and a
// cross with one coverpoint every cross shares, and a class embedding N
// covergroups, each named by the property the class declares for it (LRM
// 19.3, 19.5, 19.6, 19.4). Each step adds a coverpoint, its bins, a cross, and
// an embedded covergroup, and code sampling each once. What lowering reads to
// place one item, one bin or one embedded covergroup is that one, so the work
// each kind of read does follows N.
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked, llvm.entries walked, cpp.entries walked
// @each-adds: bytes, files 1 along cpp, mir.callables 36, mir.classes 1,
// @each-adds: mir.closures 1, mir.constants, mir.constructors 1, mir.fields 10,
// @each-adds: mir.statements 107, mir.types 14, lir.classes 1, lir.closures 1,
// @each-adds: lir.constants, lir.definitions 7, lir.functions 39,
// @each-adds: lir.members 10, lir.type steps 4, lir.types 11,
// @each-adds: mir.static data
module Top #(parameter int N = 4);
  logic clk = 0;
  logic [7:0] shared = 0;
  logic [7:0] [[v{i}|, ]];

  covergroup cg @(posedge clk);
    q: coverpoint shared;
[[    p{i}: coverpoint v{i} { bins low = {[0:127]}; bins high = {[128:255]}; }
    x{i}: cross p{i}, q;
]]
  endgroup

  class Holder;
    logic [7:0] w;
[[    covergroup g{i}; coverpoint w; endgroup
]]
    function new();
[[      g{i} = new;
]]
    endfunction
    function void sample_all();
[[      g{i}.sample();
]]
    endfunction
  endclass

  cg group = new;

  initial begin
    Holder holder = new;
[[    v{i} = 8'd200;
]]
    holder.w = 8'd3;
    holder.sample_all();
    #1 clk = 1;
    #1 if (group.p0.get_inst_coverage() != 50.0)
      $fatal(1, "a coverpoint did not count its sample");
  end
endmodule
