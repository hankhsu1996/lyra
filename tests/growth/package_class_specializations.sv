// A package declaring one parameterized class, N classes and a specialization
// of the parameterized class on each, and a module holding a handle of each
// specialization. The parameterized class names a type the package declares
// after all of them. N is how many specializations there are.
//
// Each specialization is specialized on a class of the package, so no instance
// replicates it and it is a unit of its own (LRM 8.25), lowered on its own and
// holding only what it declares; that unit, the class beside it, and the
// members a compile reads to declare and lower the two are what each step adds.
// The unit's code is one module, and nothing in it reports a place, so it has
// no record of where its pieces lie.
// @each-adds: bodies 1, files, bytes, hir.lowerings 1, hir.declarations 2,
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked,
// @each-adds: llvm.entries walked, cpp.entries walked,
// @each-adds: mir.classes 2, mir.constructors 2, mir.declared classes 3,
// @each-adds: mir.referenced declarations 1, mir.callables, mir.constants,
// @each-adds: mir.fields, mir.static properties, mir.statements, mir.types,
// @each-adds: lir.classes 2, lir.declared classes 3, lir.definitions 3,
// @each-adds: lir.constants, lir.functions, lir.members, lir.static storage,
// @each-adds: lir.type steps, lir.types, mir.static data 3
// @each-adds: design root.unit signatures 1, design root.namespace values 1,
// @each-adds: design root.construction records 1, llvm.modules 1
package p;
  typedef enum state_t;

  class Holder #(type T = int);
    T held;
    state_t state;
    function T get();
      return held;
    endfunction
  endclass

  [[class Item{i};
    int value;
  endclass
  typedef Holder #(Item{i}) holder{i}_t;
  |
  ]]

  typedef enum {kEmpty, kHeld} state_t;
endpackage

module Top #(parameter int N = 4);
  import p::*;

  [[holder{i}_t h{i};|
  ]]

  initial begin
    h{last} = new;
    h{last}.held = new;
    h{last}.held.value = N;
    h{last}.state = kHeld;
    if (h{last}.get().value != N) $fatal(1, "the last holder lost its item");
    if (h{last}.state != kHeld) $fatal(1, "the last holder lost its state");
  end
endmodule
