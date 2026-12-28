#pragma once

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/support/system_subroutine.hpp"

namespace lyra::lowering::hir_to_mir {

// The queue tasks of LRM 20.15 and `$q_full`. The call completes as one of a
// subroutine the design declares does (LRM 13.5): with what it returns and then
// its output arguments, which are written back in the steps of a block
// expression. That yields what `$q_full` returns, and for a task, which returns
// nothing, the completion itself.
template <ExprLowerer Lowerer>
auto LowerStochasticAnalysisSystemSubroutineCall(
    Lowerer& lowerer, WalkFrame frame, const hir::CallExpr& call,
    const support::StochasticAnalysisSystemSubroutineInfo& info)
    -> diag::Result<mir::Expr>;

}  // namespace lyra::lowering::hir_to_mir
