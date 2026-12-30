#pragma once

#include <span>
#include <vector>

#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/class.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::lowering::hir_to_mir {

// The runtime library and a dispatching call hold an object as the root every
// object is, while a body of a class takes the object as that class. So what
// they enter is a thunk of the class that takes no receiver: it is handed the
// object as the root, views it as the class, and does one thing on it.
//
//   static R entry(Root* object, Args... args) {
//     return static_cast<Class*>(object)->method(args...);
//   }
//
// The body the library enters for `callable` of `cls`, class `id` of `unit`:
// the callable itself where it takes no receiver -- a static method (LRM 8.10)
// -- and otherwise one such body calling exactly that callable on the object,
// declared in `unit` as a callable of `cls`, the class declaring `callable`,
// of the prototype `entry`: handed the object first, then what the callable
// takes after its receiver.
auto EntryOf(
    mir::CompilationUnit& unit, const mir::Class& cls, mir::CallableId callable,
    mir::TypeId entry) -> mir::CallableId;

// The prototype of the body the library enters for `target`, the code of a
// callable taking its object as a receiver, handed the object as `object`: the
// object, then what the callable takes after its receiver, answering what it
// answers.
[[nodiscard]] auto EntryPrototypeOf(
    const mir::CompilationUnit& unit, const mir::CallableCode& target,
    mir::TypeId object) -> mir::TypeId;

// What the thunk `thunk`, whose body `block` builds, enters other code with for
// `params`, parameters of its own: each as it was handed. A value goes on under
// a move, since the thunk does nothing with it, and where the call was made is
// no argument, since the call the thunk makes states it as its own location.
[[nodiscard]] auto ArgumentsHandedOn(
    const mir::CompilationUnit& unit, mir::Builder block,
    const mir::CallableCode& thunk, std::span<const mir::LocalId> params)
    -> std::vector<mir::ExprId>;

// Ends the body `body` of a thunk with `call`, a call resulting in `result`,
// answering what that call answers.
void AnswerWithCall(
    const mir::CompilationUnit& unit, mir::Builder body, mir::ExprId call,
    mir::TypeId result);

}  // namespace lyra::lowering::hir_to_mir
