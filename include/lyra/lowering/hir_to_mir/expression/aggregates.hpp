#pragma once

// Lowering of value-build aggregate expressions (LRM 11.4.12 concatenation,
// replication, LRM 11.4.14 streaming concatenation, and LRM 10.9 assignment
// patterns), and the dynamic-array
// constructor (LRM 7.5.1), whose expression form is a constructor-style build
// of the same family.

#include <vector>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::lowering::hir_to_mir {

class ConstraintLowerer;
struct SymbolicValue;

// An aggregate value-build means the same wherever it is written. What it
// builds settles how: a build of bits is carried out by the pass class's
// evaluation domain, so one template over the pass class serves a program and
// a constraint's solver alike; one of characters or elements builds storage,
// which only a body a program runs has, and a constraint never meets one,
// since the program computes such a value before any term reads it. A
// positional pattern is the one build whose every shape is a single operation
// of the domain, given the elements, so one template serves it. Explicit
// instantiations for the pass classes live in the implementation file. Each
// builds a value of the lowered result type, which states everything the build
// reads but what a keyed pattern reads of the declared dimension (below).
template <ExprLowerer Lowerer>
auto LowerHirConcatExpr(
    Lowerer& lowerer, WalkFrame frame, const hir::ConcatExpr& c,
    mir::TypeId result_type) -> diag::Result<mir::Expr>;
template <ValueLowerer Lowerer>
auto LowerHirIntegralConcatExpr(
    Lowerer& lowerer, WalkFrame frame, const hir::ConcatExpr& c,
    mir::TypeId result_type) -> diag::Result<ValueOf<Lowerer>>;
// The value of `result_type` whose members, in declaration order, are
// `elements`, each already at its member's type (LRM 10.9): a packed type joins
// them into its one vector, an array takes them as its element list, and a
// structure is those members and nothing more.
[[nodiscard]] auto BuildPositionalAggregate(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    mir::TypeId result_type, std::vector<mir::ExprId> elements) -> mir::Expr;

template <ValueLowerer Lowerer>
auto LowerHirAssignmentPatternExpr(
    Lowerer& lowerer, WalkFrame frame, const hir::AssignmentPatternExpr& a,
    mir::TypeId result_type) -> diag::Result<ValueOf<Lowerer>>;
template <ExprLowerer Lowerer>
auto LowerHirAssignmentPatternReplicationExpr(
    Lowerer& lowerer, WalkFrame frame,
    const hir::AssignmentPatternReplicationExpr& a, mir::TypeId result_type)
    -> diag::Result<mir::Expr>;
template <ValueLowerer Lowerer>
auto LowerHirIntegralAssignmentPatternReplicationExpr(
    Lowerer& lowerer, WalkFrame frame,
    const hir::AssignmentPatternReplicationExpr& a, mir::TypeId result_type)
    -> diag::Result<ValueOf<Lowerer>>;
// A keyed pattern is the one aggregate build whose shape is not readable from
// the lowered type: an index names an element, so resolving it to an offset
// takes the dimension, and a default stands for however many elements are
// left, which takes the element count. A packed array's type carries neither
// once it is the flat bit plane MIR gives it. A program writes the named
// elements into storage, which a constraint's value has none of.
template <ExprLowerer Lowerer>
auto LowerHirAssignmentPatternKeyedExpr(
    Lowerer& lowerer, WalkFrame frame, const hir::AssignmentPatternKeyedExpr& k,
    hir::TypeId hir_result_type, mir::TypeId result_type)
    -> diag::Result<mir::Expr>;
[[nodiscard]] auto LowerHirAssignmentPatternKeyedExpr(
    const ConstraintLowerer& lowerer, WalkFrame frame,
    const hir::AssignmentPatternKeyedExpr& k, hir::TypeId hir_result_type,
    mir::TypeId result_type) -> diag::Result<SymbolicValue>;
template <ExprLowerer Lowerer>
auto LowerHirAssociativeAssignmentPatternExpr(
    Lowerer& lowerer, WalkFrame frame,
    const hir::AssociativeAssignmentPatternExpr& a, mir::TypeId result_type)
    -> diag::Result<mir::Expr>;

template <ExprLowerer Lowerer>
auto LowerHirReplicationExpr(
    Lowerer& lowerer, WalkFrame frame, const hir::ReplicationExpr& r,
    mir::TypeId result_type) -> diag::Result<mir::Expr>;
template <ValueLowerer Lowerer>
auto LowerHirIntegralReplicationExpr(
    Lowerer& lowerer, WalkFrame frame, const hir::ReplicationExpr& r,
    mir::TypeId result_type) -> diag::Result<ValueOf<Lowerer>>;

// The stream a streaming concatenation makes (LRM 11.4.14). It has no type of
// its own, so the handler is given no result type, and the stream is as long as
// its operands together.
template <ValueLowerer Lowerer>
auto LowerHirStreamingConcatExpr(
    Lowerer& lowerer, WalkFrame frame, const hir::StreamingConcatExpr& s)
    -> diag::Result<ValueOf<Lowerer>>;

// The dynamic-array constructor `new[]` (LRM 7.5.1), which the clause admits on
// the right-hand side of a variable declaration assignment as well as a
// blocking procedural one -- and a declaration's initializer runs at time zero
// with the rest of them, so the storage it allocates is simulation-time storage
// either way.
template <ExprLowerer Lowerer>
auto LowerHirDynamicArrayNewExpr(
    Lowerer& lowerer, WalkFrame frame, const hir::DynamicArrayNewExpr& n,
    hir::TypeId hir_result_type, mir::TypeId result_type)
    -> diag::Result<mir::Expr>;

}  // namespace lyra::lowering::hir_to_mir
