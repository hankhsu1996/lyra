#pragma once

#include <optional>
#include <vector>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/subroutine_ref.hpp"
#include "lyra/lowering/hir_to_mir/clocking_event_processes.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/sampled_places.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/source/span_id.hpp"

namespace lyra::lowering::hir_to_mir {

class StructuralScopeLowerer;

// Arms, in `activate_frame`'s block, each place the code of the scope `scope`
// lowers reads the sampled value of (LRM 16.5.1, 16.9.3). A cell answers for a
// sampled value only once armed, and what arming installs is its default
// sampled value -- for a static variable, the value its declaration assigns.
// That value is in the cell once every initializer in the design has run,
// which is what puts this at activation rather than beside the initializer
// itself: a cell reached across an instance boundary is one the scope cannot
// order itself against. Every read of the scope's code is lowered before this
// runs, since each states the places it reads as it is lowered, and what reads
// a sampled value at activation comes after it.
void ArmSampledPlaces(
    const StructuralScopeLowerer& scope, const WalkFrame& activate_frame,
    const SampledPlaces& places);

// Keeps what every sampled value function `reader` lowers declares it keeps
// (LRM 16.9.3): each tick of its clock records each kept piece's sampled value,
// written into the clock's process among `processes`.
// Answers, for each function, the statement of `activate_frame`'s block
// filling its history with what each piece is before any tick, which is its
// default sampled value (LRM 16.5.1), or why the history is not yet supported.
// A fill reads the sampling it fills from, so each is placed after that is
// armed, and in the order returned, since a history kept through another reads
// that one's.
template <ExprLowerer Lowerer>
[[nodiscard]] auto KeepSampledHistories(
    Lowerer& reader, ClockingEventProcesses& processes,
    const WalkFrame& activate_frame) -> std::vector<diag::Result<mir::Stmt>>;

// Where `expr` is a piece the outermost of `frame`'s prior ticks keeps, read
// through the rest, what that history holds of it; nothing elsewhere.
template <ExprLowerer Lowerer>
[[nodiscard]] auto ReadOfKeptPiece(
    Lowerer& lowerer, const hir::Expr& expr, const WalkFrame& frame)
    -> std::optional<diag::Result<mir::Expr>>;

// `$past`: the operand where the call stands, read as of the tick the call
// names (LRM 16.9.3).
template <ExprLowerer Lowerer>
[[nodiscard]] auto LowerPastValueCall(
    Lowerer& lowerer, const WalkFrame& frame, const hir::CallExpr& call)
    -> diag::Result<mir::Expr>;

// A value change function: the sampled value of this time step -- the one
// `$sampled` gives, read here the same way -- against the one of the most
// recent strictly prior tick, because the standard defines a change as one
// against the other (LRM 16.9.3).
template <ExprLowerer Lowerer>
[[nodiscard]] auto LowerValueChangeCall(
    Lowerer& lowerer, const WalkFrame& frame, const hir::CallExpr& call,
    const hir::ValueChangeRef& ref, mir::TypeId result_type,
    source::SpanId span) -> diag::Result<mir::Expr>;

}  // namespace lyra::lowering::hir_to_mir
