#pragma once

// Lowering of block-shaped statements: `empty` and `begin...end` blocks
// (LRM 9.3). Also exposes `LowerStmtIntoChildScope`, the helper every
// control-flow statement uses to package a body / branch as its own fresh
// `mir::Block`.

#include <span>
#include <vector>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/stmt.hpp"

namespace lyra::lowering::hir_to_mir {

auto LowerEmptyStmt() -> diag::Result<mir::Stmt>;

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
    ExprLowerer& lowerer, const WalkFrame& frame,
    std::span<const hir::ProceduralVarId> declared);

auto LowerBlockStmt(
    ProcessLowerer& process, WalkFrame frame, const hir::BlockStmt& b)
    -> diag::Result<mir::Stmt>;

// Lowers a single HIR stmt into its own fresh `mir::Block`: opens a child
// block, descends through `frame.WithBlock(...)`, and packages the result as
// the new block's sole root stmt. Used wherever a control-flow node needs a
// body or branch scope (for, while, repeat, do-while, forever, if branches,
// case items).
auto LowerStmtIntoChildScope(
    ProcessLowerer& process, WalkFrame frame, hir::StmtId hir_stmt_id)
    -> diag::Result<mir::Block>;

}  // namespace lyra::lowering::hir_to_mir
