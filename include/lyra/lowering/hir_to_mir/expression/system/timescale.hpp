#pragma once

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/source/span_id.hpp"

namespace lyra::lowering::hir_to_mir {

// Lower `$timeformat` (LRM 20.4.3) into a `runtime.SetTimeFormat(...)` or
// `runtime.ResetTimeFormat()` call. The four-argument form lowers each
// operand into a value expression and routes to the set method; the
// no-argument form selects the reset method, which restores the LRM Table
// 20-3 defaults the runtime resolves.
auto LowerTimeFormatSystemSubroutineCall(
    ExprLowerer& lowerer, WalkFrame frame, const hir::CallExpr& call,
    source::SpanId span) -> diag::Result<mir::Expr>;

// Lower `$printtimescale` (LRM 20.4.2) into the write of its line to standard
// output, the sink `$display` writes to. The elaboration settles every part of
// the line, so the call holds it whole.
auto LowerPrintTimescaleSystemSubroutineCall(
    ExprLowerer& lowerer, WalkFrame frame, const hir::CallExpr& call)
    -> diag::Result<mir::Expr>;

}  // namespace lyra::lowering::hir_to_mir
