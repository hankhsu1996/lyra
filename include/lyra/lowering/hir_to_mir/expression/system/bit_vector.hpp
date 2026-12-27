#pragma once

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/system_subroutine.hpp"

namespace lyra::lowering::hir_to_mir {

// Lower an LRM 20.9 bit vector function into a count of the bits of its operand
// that hold some values, compared with one where the function asks whether the
// count is that; `$isunknown` is a question of its own, which counts nothing.
//
// The value is wholly the operand's, so the function means one thing wherever
// it is written, a constraint included (LRM 18.3), and one template over the
// pass class serves every context.
template <ValueLowerer Lowerer>
auto LowerBitVectorSystemSubroutineCall(
    Lowerer& lowerer, WalkFrame frame, const hir::CallExpr& call,
    const support::BitVectorSystemSubroutineInfo& info, source::SpanId span)
    -> diag::Result<ValueOf<Lowerer>>;

}  // namespace lyra::lowering::hir_to_mir
