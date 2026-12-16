// A child module declaring N variables, N functions and N named blocks, and a
// parent naming each through the child's instance: writing the variable,
// calling the function, and disabling the block (LRM 23.6, 13.4, 9.6.2). Each
// step adds one of each and one use of each from another unit. What lowering
// reads to reach one member of another unit is that member, so the work each
// kind of read does follows N.
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked, llvm.entries walked, cpp.entries walked
// @each-adds: bytes, mir.callables 6, mir.constants 9, mir.coroutines 1,
// @each-adds: mir.fields 5, mir.statements 42, lir.functions 5,
// @each-adds: lir.constants 9, lir.coroutines 1, lir.definitions 1,
// @each-adds: lir.members 5, mir.static data 3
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
