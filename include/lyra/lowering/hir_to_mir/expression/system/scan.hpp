#pragma once

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/support/system_subroutine.hpp"

namespace lyra::lowering::hir_to_mir {

// LRM 21.3.4.3 `$sscanf` / `$fscanf`. The parse completes with the count of
// input items, the count of outputs written and one value per output, each of
// the type its output is read at, which the parse is generic over; the call is
// modelled as a block expression whose steps bind that completion, store each
// value written into the lvalue the source named for it, and yield the count
// of input items.
template <ExprLowerer Lowerer>
auto LowerScanSystemSubroutineCall(
    Lowerer& lowerer, WalkFrame frame, const hir::CallExpr& call,
    const support::ScanSystemSubroutineInfo& info) -> diag::Result<mir::Expr>;

}  // namespace lyra::lowering::hir_to_mir
