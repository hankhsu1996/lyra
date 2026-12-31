#pragma once

// Lowering of an assignment (LRM 10.4, 11.3.6) and of an increment or
// decrement (LRM 11.4.2).
//
// A write yields nothing, so each comes in two forms. Where the source reads
// its value it lowers to steps that hold what the write stores and yield that;
// where nothing reads it -- a statement, a loop's initializer or step -- it
// lowers to the write alone.

#include <span>
#include <vector>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/source/span_id.hpp"

namespace lyra::lowering::hir_to_mir {

// An assignment whose value is read: the value is what it stores, the right
// side converted to the target's type, held once (LRM 11.3.6). Only a blocking
// assignment stands where a value is read.
auto LowerHirAssignExpr(
    ExprLowerer& lowerer, WalkFrame frame, const hir::AssignExpr& a,
    mir::TypeId result_type) -> diag::Result<mir::Expr>;

// An assignment whose value nothing reads: the write, placed where the
// statement is reached or due later (LRM 10.4).
auto LowerHirAssignWrite(
    ExprLowerer& lowerer, WalkFrame frame, const hir::AssignExpr& a)
    -> diag::Result<mir::Expr>;

// Whether executing `assign` as a statement does nothing but read and schedule
// one update for this time slot's NBA region (LRM 10.4.2): it carries no
// control, and neither its value nor its target calls, writes, or may fail.
[[nodiscard]] auto OnlySchedulesAnUpdate(
    const ExprLowerer& lowerer, const hir::AssignExpr& assign) -> bool;

// A statement that only schedules an update, and the piece of source it is.
struct ScheduledUpdate {
  const hir::AssignExpr* assign = nullptr;
  source::SpanId span;
};

// The statements scheduling `updates`, which stand one after another in the
// source: one for each closure of the NBA region, whose body performs its
// updates in order, and so one for them all unless what they keep grows large.
// What a closure keeps is evaluated in a block of its own, so it ends there.
//
// Scheduling an effect costs the same whatever the effect does, so statements
// that need not each pay for it share it. Nothing can tell: each of them only
// reads, so nothing observes that an update is scheduled only after a later
// statement has read, and the updates land with nothing between them that was
// not between them already, since what one wakes runs once the region's
// effects are done.
auto LowerUpdates(
    ExprLowerer& lowerer, const WalkFrame& frame,
    std::span<const ScheduledUpdate> updates)
    -> diag::Result<std::vector<mir::Stmt>>;

// An increment or decrement whose value is read: the value the target held
// before the step for a postfix form, after it for a prefix one.
auto LowerHirIncDecExpr(
    ExprLowerer& lowerer, WalkFrame frame, const hir::IncDecExpr& inc,
    mir::TypeId result_type) -> diag::Result<mir::Expr>;

// An increment or decrement whose value nothing reads: the target updated by
// one, which is `target += 1` or `target -= 1`.
auto LowerHirIncDecWrite(
    ExprLowerer& lowerer, WalkFrame frame, const hir::IncDecExpr& inc)
    -> diag::Result<mir::Expr>;

// A blocking assignment whose left-hand side `lhs` is a join of lvalues (LRM
// A.8.5) -- a concatenation, an assignment pattern, a stream -- as steps of
// `frame`'s block: what is stored evaluated once, and each place given its
// share. An assignment operator applies to what the places hold together (LRM
// 11.4.1). Answers what was stored, which is the assignment's value (LRM
// 11.3.6).
auto AssignToJoin(
    ExprLowerer& lowerer, const WalkFrame& frame, const hir::AssignExpr& assign,
    const hir::Expr& lhs) -> diag::Result<mir::ExprId>;

}  // namespace lyra::lowering::hir_to_mir
