#pragma once

// Lowering of `disable` naming a block or a task (LRM 9.6.2), and of the scopes
// such a name reaches. An activation of a body stands inside a scope while a
// variable of the activation's says so, which the code assigns where it enters
// the scope and wherever it leaves it; a `disable` reads that variable.

#include <functional>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/static_cell_binding.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/stmt.hpp"

namespace lyra::lowering::hir_to_mir {

// The address of the target a scope owns and a `disable` invalidates, as a cell
// of `target`'s home reached where it sits. A target is storage rather than a
// value, so what every operation on one takes is its address.
[[nodiscard]] auto CancellationTarget(
    ProcessLowerer& process, const WalkFrame& frame,
    const StaticStorageHome& target) -> mir::ExprId;

// The address of the target a name of a block or a task reaches: a scope of
// this body's own declaration scope is a cell reached where it sits, one
// anywhere else is reached through the route to it.
[[nodiscard]] auto NamedTarget(
    ProcessLowerer& process, const WalkFrame& frame,
    const hir::DisableTarget& target) -> mir::ExprId;

// Tells the target of each named scope of the body `process` lowers where it is
// written: in that body, directly inside which other target, and whether as the
// outermost scope of a process. Built where `frame` stands, as the storage of
// the body's cells is constructed.
void PlaceCancellationTargets(
    ProcessLowerer& process, const WalkFrame& frame,
    const CancellableBodyCell& body);

// Makes the activation the instance keeps for the static process `process`
// lowers one of its body, for as long as the instance stands.
void EnrollProcessActivation(ProcessLowerer& process, const WalkFrame& frame);

// `frame` where a call or a start of the code it lowers begins, as an
// activation of its own that a `disable` finds until the block `frame` is
// lowering ends.
[[nodiscard]] auto BeginActivation(
    ProcessLowerer& process, const WalkFrame& frame) -> WalkFrame;

// The same where all that code runs is `stmt`, which needs to be found only
// where it can come to stand inside a named scope.
[[nodiscard]] auto BeginActivationOf(
    ProcessLowerer& process, const WalkFrame& frame, hir::StmtId stmt)
    -> WalkFrame;

// The statement `scope`, a block, a fork or a task of the body, is, whose own
// code `lower` appends to the block the frame it is handed is lowering. Where
// the source named the scope, the activation stands inside it from ahead of
// that code until it is left, however it is left, and one that a `disable`
// makes leave goes on at the statement after this one. A `disable` reaches a
// scope by naming it, so one the source left unnamed is a plain block.
[[nodiscard]] auto BuildScope(
    ProcessLowerer& process, const WalkFrame& frame,
    hir::ProceduralScopeId scope,
    const std::function<diag::Result<void>(const WalkFrame& inside)>& lower)
    -> diag::Result<mir::Stmt>;

// Lowers `disable <named block or task>` to the one call that carries the
// whole statement: it invalidates the named target, wakes or ends what is
// inside it, and leaves the disabling execution when that execution is inside
// the target too. Written inside the very scope it names, that last is a jump
// past it, and in code that runs as a function call it ends the scope for that
// call alone.
auto LowerDisableStmt(
    ProcessLowerer& process, WalkFrame frame, const hir::DisableStmt& d)
    -> diag::Result<mir::Stmt>;

}  // namespace lyra::lowering::hir_to_mir
