#pragma once

#include <cstdint>
#include <optional>
#include <vector>

#include "lyra/hir/instance_position.hpp"
#include "lyra/hir/resolved_method.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/hir_to_mir/class_shape.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/enclosing_hops.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/field.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/source/span_id.hpp"

namespace lyra::mir {
class CompilationUnit;
struct Block;
struct SuppliedPositions;
}  // namespace lyra::mir

namespace lyra::lowering::hir_to_mir {

class ExprLowerer;
class UnitLowerer;

// A body once the parameters it takes ahead of its formals are bound: the
// parameters in order; the one of them the body runs on, which says what
// storage it reaches -- its object, or, for a body run on none, what its class
// keeps of where an object was made -- absent where it takes none; and the
// frame its statements lower under.
struct BoundImplicitParameters {
  std::vector<mir::LocalId> params;
  std::optional<mir::LocalId> runs_on;
  WalkFrame frame;
};

// Binds what a body of `owner` of the given form takes ahead of its formals,
// each under its own identity so a closure inside the body reaches it by
// capture: the object for any body run on one, then what the class keeps of
// where an object was made, for a body no object records it for. A
// covergroup's class keeps what declares the covergroup, which a
// type-associated body and the one recording it in a new object are handed --
// the latter writing it first into the member the object records it in -- and
// reach it through; a class with run-time classes keeps the one an object is
// of, which a type-associated body is handed and holds. Any other keeps the way
// `frame` reaches them. A body taking an object that lives while referenced
// also holds a share of it from where it begins (LRM 8.29), which its closures
// capture to keep the object.
auto BindImplicitParameters(
    const UnitLowerer& unit_lowerer, const WalkFrame& frame,
    const ClassShape& owner, CallableForm form) -> BoundImplicitParameters;

// The same bindings, for code that reads a body's text without entering it --
// what the body accesses (LRM 9.2.2.2.1) -- handed only `on`, an erased
// address of what the body runs on: each binding is a local of `frame`'s block
// starting at `on`, and none is a parameter. A body runs on one thing, so `on`
// restores the one binding entering it would make `runs_on`; a body run on
// none restores nothing. Nothing holds a share, since nothing the reading
// computes outlives it.
auto RestoreImplicitParameters(
    const UnitLowerer& unit_lowerer, const WalkFrame& frame,
    const ClassShape& owner, CallableForm form, mir::ExprId on)
    -> BoundImplicitParameters;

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
// runs on, made on that object with `arguments` past `self` and answering
// `result`, added to the frame's block.
auto BuildOwnCallExpr(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    mir::CallableId callable, std::vector<mir::ExprId> arguments,
    mir::TypeId result) -> mir::ExprId;

// Where each piece of `supplied`, the text a bind directive wrote into the
// unit's objects (LRM 23.11), lies for the object `frame`'s body runs on, read
// from the member the object holds it in, as a value added to the frame's
// block. Only the unit's own scope holds it, since a bind writes only into
// that scope.
auto BuildOwnSuppliedPositions(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const mir::SuppliedPositions& supplied) -> mir::ExprId;

// Where `piece` was written, as the value of the library's location type,
// added to `frame`'s block, read for the object the body runs on where a bind
// directive wrote the piece.
auto BuildSourceLocationIn(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    source::SpanId piece) -> mir::ExprId;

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

// The run-time class the body `frame` lowers runs as (LRM 6.22, 8.25), read
// where the body holds it, added to the frame's block.
auto BuildOwnRunTimeClass(
    const WalkFrame& frame, const mir::CompilationUnit& unit) -> mir::ExprId;

// The member `member` of the object `object` points at, in which the object
// records the run-time class it was made of (LRM 6.22, 8.25), as a place; and
// the run-time class the code of the class at `super_depth` among the classes
// of the object's lineage that have run-time classes runs as, read off the one
// recorded there. Each added to `block`.
auto BuildRunTimeClassMember(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId object,
    const mir::ClassFieldTarget& member) -> mir::ExprId;
auto BuildPrimarySuperOfObject(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId object,
    const mir::ClassFieldTarget& member, std::uint32_t super_depth)
    -> mir::ExprId;

// The instance at `position` among those the run-time class `run_time_class`
// is applied to, as the scope every instance is, and the run-time class at
// `position` among those its bodies name, each added to `block`.
auto BuildRunTimeClassInstance(
    const mir::CompilationUnit& unit, mir::Builder block,
    mir::ExprId run_time_class, hir::InstancePosition position) -> mir::ExprId;
auto BuildRunTimeClassResolvedClass(
    const mir::CompilationUnit& unit, mir::Builder block,
    mir::ExprId run_time_class, hir::RunTimeClassReferenceId reference)
    -> mir::ExprId;

// What the library is handed to name the class the code `frame` lowers names by
// `named` (LRM 8.25): the run-time class the body runs as, and the class's
// position among those it resolves. Each added to the frame's block.
auto OperandsNamingResolvedDefinition(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const hir::ResolvedDefinition& named) -> std::vector<mir::ExprId>;

// The run-time class the static method `method`, one the run-time class the
// body `frame` lowers runs as resolves, is entered with (LRM 8.10, 8.25),
// added to the frame's block.
auto BuildRunTimeClassOfResolvedMethod(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    hir::ResolvedMethodId method) -> mir::ExprId;

// The run-time class of the class `cls` applied to `instances`, each the scope
// an instance is, in the class's order of them (LRM 6.22, 8.25), and made from
// `pattern` where the program states one: the one the run already loaded of
// those, or a new one the run links before anything runs. Added to `block`.
auto BuildLoadRunTimeClass(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ClassId cls,
    const std::optional<hir::RunTimeClassPattern>& pattern,
    std::vector<mir::ExprId> instances) -> mir::ExprId;

// The run-time class `named` is, which the program states before it runs
// (LRM 8.25), as its address. Added to `block`.
auto BuildProgramRunTimeClassRead(
    const mir::CompilationUnit& unit, mir::Builder block,
    const hir::ProgramRunTimeClass& named) -> mir::ExprId;

// The run-time class `reach` names from where `frame` stands: one the scope
// the body counts from loaded as it resolved, which `lowerer` keeps a member
// for, one the run-time class the body runs as names, or one the program
// states.
auto BuildReachedRunTimeClass(
    const ExprLowerer& lowerer, const WalkFrame& frame,
    const hir::RunTimeClassReach& reach) -> mir::ExprId;

// The instance a new object of a covergroup's class records, or a
// type-associated call hands the class, reached from where `frame` stands -- a
// climb, or the end of a route `lowerer` holds -- and handed over as the scope
// every instance is, which is how the class takes it.
auto BuildImplicitInstanceArgument(
    const ExprLowerer& lowerer, const WalkFrame& frame,
    const hir::InstanceReach& reach) -> mir::ExprId;

// What declares a covergroup, reached from where `frame` stands as `reach`
// says, and handed over as a type-associated call and a new object of the
// covergroup's class take it.
auto BuildReachedDeclarer(
    const ExprLowerer& lowerer, const WalkFrame& frame,
    const hir::DeclarerReach& reach) -> mir::ExprId;

// The same for a covergroup declared where the body `frame` writes stands: the
// instance that body counts its outward references from, or the run-time class
// it runs as.
auto BuildOwnDeclarer(
    const mir::CompilationUnit& unit, const WalkFrame& frame, DeclarerKind kind)
    -> mir::ExprId;

// Appends to `block` the recording, in the new object `reaches` designates -- a
// handle or a pointer reaching an object of the covergroup's class `cls` -- of
// `declarer`, what declares the covergroup (LRM 19.3, 19.4). It is a call of
// the body of the class recording it, which hands the class it extends what
// declares that one.
void AppendDeclarerRecord(
    const UnitLowerer& unit_lowerer, mir::Builder block, mir::ClassId cls,
    mir::ExprId reaches, mir::ExprId declarer);

// A new object of the class `cls`, held by a local of the block `frame` is
// lowering, of the handle type `handle`, its constructor entered with
// `arguments`. Where the class is a covergroup's whose declarer tells its type
// from others (LRM 6.22, 8.25), `declarer` is that, recorded in the object
// between its creation and its constructor, so nothing runs on the object
// before it records it. Answers a read of the local.
auto BuildNewObject(
    const UnitLowerer& unit_lowerer, const WalkFrame& frame, mir::ClassId cls,
    mir::TypeId handle, std::optional<mir::ExprId> declarer,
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
