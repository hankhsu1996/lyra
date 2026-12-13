#pragma once

// Lowering of the `inside` operator (LRM 11.4.13). The set reduces to the
// disjunction of each member's own test, so what a member stands for is decided
// once per member and never by this level.

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::lowering::hir_to_mir {

// The `inside` operator's meaning is independent of where it is written, a
// constraint included (LRM 18.3), so one template over the pass class serves
// every context; explicit instantiations live in the implementation file.
template <ValueLowerer Lowerer>
auto LowerHirInsideExpr(
    Lowerer& lowerer, WalkFrame frame, const hir::InsideExpr& in,
    mir::TypeId result_type) -> diag::Result<ValueOf<Lowerer>>;

}  // namespace lyra::lowering::hir_to_mir
