#pragma once

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/stmt.hpp"

namespace lyra::lowering::hir_to_mir {

// `$system` called as a function (LRM 20.17.1): a `runtime.RunHostCommand(...)`
// call. The commanded form carries the command line as an SV `string`; the
// no-argument form carries nothing and reaches the host with the null command.
// Both yield the host's answer as an SV `int`.
template <ExprLowerer Lowerer>
auto LowerHostCommandSystemSubroutineCall(
    Lowerer& lowerer, WalkFrame frame, const hir::CallExpr& call)
    -> diag::Result<mir::Expr>;

// `$system` called as a task (LRM 20.17.1): the same command run, with no
// answer, as a statement.
auto LowerHostCommandSystemSubroutineCallStmt(
    ProcessLowerer& process, WalkFrame frame, const hir::CallExpr& call)
    -> diag::Result<mir::Stmt>;

}  // namespace lyra::lowering::hir_to_mir
