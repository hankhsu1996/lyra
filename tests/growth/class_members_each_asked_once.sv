// A class declaring N of each member a class can: an instance and a static
// property, a method declared `extern` whose formal takes a default, and a
// constraint block overriding its base's of the same name (LRM 8.3, 8.9, 8.24,
// 13.5.3, 18.5.2). Each step adds one of each, and code naming each of them
// once: a call of the method leaving its default to the class, and a check of
// what randomization chose under the constraint. What lowering reads to answer
// a question about one member is that member, so the work each kind of read
// does follows N.
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked, llvm.entries walked, cpp.entries walked
// @each-adds: bytes, mir.callables 11, mir.constants 1, mir.fields 2,
// @each-adds: mir.static properties 4, mir.statements 82,
// @each-adds: lir.functions 11, lir.constants 1, lir.definitions 2,
// @each-adds: lir.members 2, mir.static data 6, lir.static storage 4
class Base;
  rand bit [7:0] [[r{i}|, ]];
[[  constraint c{i} { r{i} < 8'd200; }
]]
endclass

class Item extends Base;
[[  int p{i};
  static int s{i};
  constraint c{i} { r{i} < 8'd50; }
  extern function int get{i}(int by = p{i});
]]
endclass

[[function int Item::get{i}(int by);
  return by + s{i};
endfunction
]]

module Top #(parameter int N = 4);
  initial begin
    automatic Item item = new;
    automatic int sum = 0;
[[    item.p{i} = 1;
    Item::s{i} = 1;
    sum += item.get{i}();
]]
    if (sum != 2 * N) $fatal(1, "a method left its default to the class and missed");
    if (!item.randomize()) $fatal(1, "randomize found no solution");
[[    if (item.r{i} >= 8'd50) $fatal(1, "an overriding constraint did not hold");
]]
  end
endmodule
