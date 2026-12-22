#pragma once

// Lowering of block-shaped statements: `empty` and `begin...end` blocks
// (LRM 9.3). Also exposes `LowerStmtIntoChildScope`, the helper every
// control-flow statement uses to package a body / branch as its own fresh
// `mir::Block`.

#include <optional>
#include <span>
#include <string>
#include <vector>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/stmt.hpp"

namespace lyra::lowering::hir_to_mir {

auto LowerEmptyStmt(std::optional<std::string> label)
    -> diag::Result<mir::Stmt>;

// Brackets an already-lowered `body` with the extent of `target` (LRM 9.6.2),
// so a `disable` reaches every execution inside it and a check finds the target
// among the ones that execution is inside. The extent is a region binding the
// effect leaving the body: it lands the effect here when the `disable` it
// carries lands here, so execution resumes at the statement after the region,
// and raises it again for the region where it does land. `target` is the cell
// the scope owns; a named block, a named fork, and a task each build one alike.
auto BuildTargetExtent(
    ProcessLowerer& process, const WalkFrame& frame, mir::Block&& body,
    const StaticStorageHome& target) -> mir::StmtData;

// The variables that `statements`, a scope's own statements, declare, in
// order.
[[nodiscard]] auto VariablesDeclaredBy(
    const hir::ProceduralBody& body, std::span<const hir::StmtId> statements)
    -> std::vector<hir::ProceduralVarId>;

// LRM 6.21: an automatic variable a detached fork branch borrows can outlive
// the scope that declares it, so each such variable among `declared` is
// promoted into a cell of its own, held by a shared pointer made in the frame's
// block, and the pointer is recorded so the variable's declaration and its
// references reach the cell through it. A branch keeps each cell it names alive
// by holding a by-value copy of its pointer. `declared` is every variable the
// scope being entered declares; which of them are promoted is the variables'
// own statement.
void OpenActivationScope(
    ProcessLowerer& process, const WalkFrame& frame,
    std::span<const hir::ProceduralVarId> declared);

auto LowerBlockStmt(
    ProcessLowerer& process, WalkFrame frame, std::optional<std::string> label,
    const hir::BlockStmt& b) -> diag::Result<mir::Stmt>;

// The address of the target a region claims and a `disable` invalidates (LRM
// 9.6.2), as a cell of `target`'s home reached where it sits. A target is
// storage rather than a value, so what every operation on one takes is its
// address.
[[nodiscard]] auto CancellationTarget(
    ProcessLowerer& process, const WalkFrame& frame,
    const StaticStorageHome& target) -> mir::ExprId;

// The address of the target a name of a block or a task reaches: a scope of
// this body's own declaration scope is a cell reached where it sits, one
// anywhere else is reached through the route to it.
[[nodiscard]] auto NamedTarget(
    ProcessLowerer& process, const WalkFrame& frame,
    const hir::DisableTarget& target) -> mir::ExprId;

// Lowers `disable <named block or task>` (LRM 9.6.2) to the one call that
// carries the whole statement: it invalidates the named target, wakes or ends
// what is inside it, and leaves the disabling execution when that execution is
// inside the target too.
auto LowerDisableStmt(
    ProcessLowerer& process, WalkFrame frame, std::optional<std::string> label,
    const hir::DisableStmt& d) -> diag::Result<mir::Stmt>;

// Lowers a single HIR stmt into its own fresh `mir::Block`: opens a child
// block, descends through `frame.WithBlock(...)`, and packages the result as
// the new block's sole root stmt. Used wherever a control-flow node needs a
// body or branch scope (for, while, repeat, do-while, forever, if branches,
// case items).
auto LowerStmtIntoChildScope(
    ProcessLowerer& process, WalkFrame frame, hir::StmtId hir_stmt_id)
    -> diag::Result<mir::Block>;

}  // namespace lyra::lowering::hir_to_mir
