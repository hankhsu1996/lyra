// A package declaring N of each thing a package can: a variable, a function, a
// parameter and a class (LRM 26.2), and a module naming each once through the
// package. Each step adds one of each and one use of each. What lowering
// reads to answer a name of one package member is that member, so the work
// each kind of read does follows N.
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked, llvm.entries walked, cpp.entries walked
// @each-adds: bytes, files 1 along cpp, mir.callables 12, mir.classes 1,
// @each-adds: mir.constants 5, mir.constructors 1, mir.declared callables 1,
// @each-adds: mir.declared classes 1, mir.fields 1,
// @each-adds: mir.referenced declarations 1, mir.statements 51,
// @each-adds: mir.static properties 1, mir.static variables 2, mir.types 9,
// @each-adds: lir.classes 1, lir.constants 5, lir.declared classes 1,
// @each-adds: mir.static data 1,
// @each-adds: lir.definitions 1, lir.functions 17, lir.members 1,
// @each-adds: lir.static storage 3, lir.types 10
package p;
[[  int v{i} = 1;
  localparam int k{i} = 1;
  function automatic int f{i}(int a);
    return a + v{i};
  endfunction
  class C{i};
    int x = k{i};
  endclass
]]
endpackage

module Top #(parameter int N = 4);
  initial begin
    automatic int sum = 0;
[[    begin
      automatic p::C{i} c = new;
      sum += p::f{i}(p::k{i}) + c.x;
    end
]]
    if (sum != 3 * N) $fatal(1, "a package member read the wrong declaration");
  end
endmodule
