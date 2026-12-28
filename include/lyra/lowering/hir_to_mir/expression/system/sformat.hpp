#pragma once

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/support/system_subroutine.hpp"

namespace lyra::lowering::hir_to_mir {

// The value a call yields (LRM 21.3.3), which `$sformatf` alone has: `$sformat`
// and the `$swrite` tasks write an output argument and yield nothing, so a call
// of one is lowered only as a statement.
template <ExprLowerer Lowerer>
auto LowerSFormatSystemSubroutineCall(
    Lowerer& lowerer, WalkFrame frame, const hir::CallExpr& call,
    const support::SFormatSystemSubroutineInfo& info)
    -> diag::Result<mir::Expr>;

// LRM 21.3.3 statement-position entry. The `$sformat` / `$swrite*` output_var
// needs no copy-out wrapper -- it is a single lvalue fully overwritten by the
// call result, so a plain `AssignExpr` covers LRM 13.5 lvalue-binding order;
// `$sformatf` in statement position is an ordinary discard.
auto LowerSFormatSystemSubroutineCallStmt(
    ProcessLowerer& process, WalkFrame frame, const hir::CallExpr& call,
    const support::SFormatSystemSubroutineInfo& info)
    -> diag::Result<mir::Stmt>;

}  // namespace lyra::lowering::hir_to_mir
