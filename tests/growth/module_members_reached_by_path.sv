// A child module declaring N variables, N functions and N named blocks, and a
// parent naming each through the child's instance: writing the variable,
// calling the function, and disabling the block (LRM 23.6, 13.4, 9.6.2). Each
// step adds one of each and one use of each from another unit. What lowering
// reads to reach one member of another unit is that member, so the work each
// kind of read does follows N.
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked, llvm.entries walked, cpp.entries walked
// @each-adds: bytes, mir.callables 7, mir.constants 4, mir.coroutines 1,
// @each-adds: mir.fields 5, mir.statements 51, lir.functions 6,
// @each-adds: lir.constants 4, lir.coroutines 1, lir.members 5,
// @each-adds: mir.static data 2
module Child #(parameter int N = 4);
[[  int v{i};
  function automatic int f{i}();
    return v{i};
  endfunction
  initial begin : w{i}
    #10 v{i} = 0;
  end
]]
endmodule

module Top #(parameter int N = 4);
  Child #(N) c();
  initial begin
    automatic int sum = 0;
[[    disable c.w{i};
    c.v{i} = 1;
    sum += c.f{i}();
]]
    #20;
    if (sum != N) $fatal(1, "a call by path read the wrong variable");
[[    if (c.v{i} != 1) $fatal(1, "a disabled block still ran");
]]
  end
endmodule
