// A package declaring one parameterized class, N classes and a specialization
// of the parameterized class on each, and a module holding a handle of each
// specialization. The parameterized class names a type the package declares
// after all of them. N is how many specializations there are.
//
// The parameterized class does nothing with an object of the class it is given
// but hold it, so its code is the same whichever class that is, and every
// specialization runs one body (LRM 8.25): a step adds no body and no module.
// It adds the class the specialization is given, which the C++ path writes a
// file for, and the specialization's run-time class: its record, and where the
// handle to its static properties is kept. Each specialization is still
// lowered, since that is what says its code is the same: its declaration is
// worked out once to find what unit it is of, once as that unit for what names
// it to read, and once to lower its body.
// @each-adds: files 1 along cpp, bytes, hir.lowerings 1, hir.declarations 3,
// @each-adds: hir.members read, hir.entries walked, mir.entries walked,
// @each-adds: lir.entries walked,
// @each-adds: llvm.entries walked, cpp.entries walked,
// @each-adds: mir.classes 1, mir.constructors 1, mir.declared classes 2,
// @each-adds: mir.callables, mir.constants,
// @each-adds: mir.fields, mir.static properties, mir.statements, mir.types,
// @each-adds: mir.static data 2, mir.static variables 1,
// @each-adds: lir.classes 1, lir.declared classes 1, lir.definitions 2,
// @each-adds: lir.constants, lir.functions, lir.members, lir.static storage,
// @each-adds: lir.types
// @each-adds: design root.unit signatures 1, design root.namespace values 1,
// @each-adds: design root.construction records 1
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
