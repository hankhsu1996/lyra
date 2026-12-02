#pragma once

#include <optional>
#include <variant>
#include <vector>

#include "lyra/base/overloaded.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/hir_to_mir/class_shape.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/enclosing_hops.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::mir {
class CompilationUnit;
struct Block;
}  // namespace lyra::mir

namespace lyra::lowering::hir_to_mir {

class UnitLowerer;

// A body once the parameters it takes ahead of its formals are bound: the
// parameters in order, and the frame its statements lower under.
struct BoundImplicitParameters {
  std::vector<mir::LocalId> params;
  WalkFrame frame;
};

// Binds what a body of `owner` of the given form takes ahead of its formals,
// each under its own identity so a closure inside the body reaches it by
// capture: the object for any body run on one, then, where the class belongs
// to an instance, that instance for a body no object records it for -- a
// type-associated one, or the one recording it in a new object, which writes
// it first into the member the object records it in. A body handed the
// instance reaches it through that parameter; any other keeps the way `frame`
// reaches it. A body taking an object that lives while referenced also holds a
// share of it from where it begins (LRM 8.29), which its closures capture to
// keep the object.
auto BindImplicitParameters(
    const UnitLowerer& unit_lowerer, const WalkFrame& frame,
    const ClassShape& owner, CallableForm form) -> BoundImplicitParameters;

// Makes the place of the current body's `self` binding: a direct `LocalRef` in
// a directly-invoked body or where a closure took the address from the share
// it captured, or a field access over the closure receiver where `self`
// itself was captured. Forming it appends any closure-receiver operand to
// `frame.current_block`, and the caller adds the returned place to
// that same block, reading it where it stands as a value. The place is typed
// as the binding is, the borrowed pointer to the enclosing object. This is the
// one place the self place is formed -- every field access, cross-unit deref,
// closure self-capture, and runtime-effect engine handle starts from it.
auto MakeSelfRefExpr(const WalkFrame& frame) -> mir::Expr;

// Whether `expr` is `this` (LRM 8.11), the object the running body was invoked
// on: never null, and kept alive by that invocation, so a call made on it needs
// no handle of its own.
auto IsThisHandle(const hir::Expr& expr) -> bool;

// LRM 8.11 `this`: the handle referring to the object the body runs on. Every
// body of a class holds a share of its object from where it begins, which is
// such a handle (LRM 8.29), so `this` is a copy of it.
auto BuildThisHandle(const WalkFrame& frame) -> mir::Expr;

// The object `reaches` designates, as a place -- `*reaches` -- added to
// `block`, or the place itself where `reaches` is its address. A member is
// reached on an object, so this is what a field access or a call is made on
// wherever a handle, a pointer, or a write in progress reaches it.
auto BuildObjectDeref(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId reaches)
    -> mir::ExprId;

// The field `field`, of type `type`, of the object `frame`'s body runs on, as a
// place added to `block`.
auto BuildOwnFieldExpr(
    const mir::CompilationUnit& unit, mir::Builder block,
    const WalkFrame& frame, mir::ClassFieldTarget field, mir::TypeId type)
    -> mir::ExprId;

// A call of `callable`, a function of the class of the object `frame`'s body
// runs on that takes nothing past `self`, made on that object and answering
// `result`, added to the frame's block.
auto BuildOwnCallExpr(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    mir::CallableId callable, mir::TypeId result) -> mir::ExprId;

// A borrowed pointer to the object `reaches` designates -- a handle, a
// pointer, or a write in progress -- as a call dispatching on the object or
// viewing it as a class it extends takes the object.
auto BuildObjectPointer(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId reaches)
    -> mir::ExprId;

// `object`, a pointer to an object, as `pointer`, a pointer to a class that
// object is an object of: the operand unchanged when it already is one,
// otherwise converted -- what C++ writes as a conversion between pointers to a
// class and its base. Every object of the design hierarchy is a scope, so what
// holds objects of several classes holds each as the scope it is, and a use
// naming the class views it as that class.
[[nodiscard]] auto ObjectAs(
    mir::Builder block, mir::ExprId object, mir::TypeId pointer) -> mir::ExprId;

// A pointer to the object of the scope `hops` scopes out from the one the
// current body counts from (LRM 23.9), as that scope's class. At hops 0 it is
// that scope itself; each scope out is read from the member the scope inside
// it keeps it in, as an inner class reaches its enclosing instance, so the
// climb is as many member reads as scopes. Shared by a structural field access
// and a call to a subroutine declared in an enclosing scope.
auto BuildEnclosingScopeReceiver(
    const WalkFrame& frame, const mir::CompilationUnit& unit,
    mir::EnclosingHops hops) -> mir::ExprId;

// The instance a new object of a class that belongs to one records, or a
// type-associated call hands the class, reached from where `frame` stands -- a
// climb, or the end of a route `lowerer` holds -- and handed over as the scope
// every instance is, which is how the class takes it.
template <typename Lowerer>
auto BuildImplicitInstanceArgument(
    const Lowerer& lowerer, const WalkFrame& frame,
    const hir::DeclaringInstanceReach& reach) -> mir::ExprId {
  const auto& unit = lowerer.Owner().Unit();
  const mir::ExprId reached = std::visit(
      Overloaded{
          [&](hir::StructuralHops hops) {
            return BuildEnclosingScopeReceiver(
                frame, unit, mir::EnclosingHops{hops.value});
          },
          [&](const hir::RoutedObjectRef& routed) {
            return lowerer.RouteEnd(frame, routed.id);
          }},
      reach);
  return frame.Builder().Add(
      mir::Expr{
          .data =
              mir::CastExpr{
                  .operand = frame.Builder().AsValue(unit.types, reached)},
          .type = unit.builtins.scope_ptr});
}

// Appends to `block` the recording, in the new object `reaches` designates -- a
// handle or a pointer reaching an object of the class `cls` -- of `instance`,
// the instance the class belongs to (LRM 6.22): a call of the body of the
// class recording it, which hands each class the class extends the instance
// that class belongs to.
void AppendDeclaringInstanceRecord(
    const UnitLowerer& unit_lowerer, mir::Builder block, mir::ClassId cls,
    mir::ExprId reaches, mir::ExprId instance);

// A new object of the class `cls`, held by a local of the block `frame` is
// lowering, of the handle type `handle`, its constructor entered with
// `arguments`. Where the class belongs to an instance (LRM 6.22), `instance`
// is that instance, recorded in the object between its creation and its
// constructor, so nothing runs on the object before it records the instance.
// Answers a read of the local.
auto BuildNewObject(
    const UnitLowerer& unit_lowerer, const WalkFrame& frame, mir::ClassId cls,
    mir::TypeId handle, std::optional<mir::ExprId> instance,
    std::vector<mir::ExprId> arguments) -> mir::ExprId;

// Builds a read of a structural var through the current body's `self`:
// `(*self).field`. The result type is the var's declared MIR
// storage type, read from the enclosing scope reached by `hops` (a wrapper
// type for observable storage, the value type otherwise) -- a fact that lives
// only in the MIR scope, not in HIR, so it is read here rather than passed
// down.
auto BuildStructuralFieldAccessExpr(
    const WalkFrame& frame, const mir::CompilationUnit& unit,
    mir::EnclosingHops hops, mir::FieldId var) -> mir::Expr;

// The same read of `field`, a member of the scope's object that a class it
// extends may declare -- what the scope's unit published of it -- so the
// member is named by that class and its type is handed in rather than read
// off the scope's own class.
auto BuildStructuralFieldAccessExpr(
    const WalkFrame& frame, const mir::CompilationUnit& unit,
    mir::EnclosingHops hops, const mir::ClassFieldTarget& field,
    mir::TypeId field_type) -> mir::Expr;

// A reference to the cell `cell` denotes (LRM 13.5.2): a reference
// construction added to `block`, whose result type is the library's reference
// to `pointee` -- or `cell` itself where it already is a reference of either
// kind. The body that holds the resulting reference reads / writes the live
// cell through it. Used for a `ref` / `const ref` actual and for a
// by-reference closure capture.
auto BuildReferenceArg(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId cell,
    mir::TypeId pointee) -> mir::ExprId;

}  // namespace lyra::lowering::hir_to_mir
