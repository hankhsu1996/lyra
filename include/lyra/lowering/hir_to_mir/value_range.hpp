#pragma once

#include <optional>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::lowering::hir_to_mir {

// The bounds a value range holds the values between, each included, the lower
// first, as values of the frame's block. A side the source left open with `$`
// has none, and leaves nothing out there (LRM 11.4.13).
struct ValueRangeBounds {
  std::optional<mir::ExprId> lo;
  std::optional<mir::ExprId> hi;
};

// The tolerance `tolerance`, a value of the frame's block, taken at the type
// `center_type` of the center it is a tolerance of, as `type(A)'(tolerance)`
// takes it (LRM 11.4.13): a real tolerance of an integral center has its
// fraction dropped toward zero, where any other conversion of a real rounds.
[[nodiscard]] auto ToleranceAtCenterType(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    mir::TypeId center_type, mir::ExprId tolerance) -> mir::ExprId;

// The bounds of `range`, its every operand evaluated once. A tolerance range is
// the plain range LRM 11.4.13 defines from its center A: [A-T : A+T] at A's
// type, the tolerance T being the one written for `+/-` and A*B/100.0 for
// `+%-`, taken at A's type with any fraction dropped where A is integral, and
// the two bounds swapped where the upper comes out below the lower. Every
// range whose bounds are values -- in a set membership, a distribution, a bin
// -- is read from here; a constraint states as terms the bounds a random
// variable decides. One template over the pass class serves both contexts;
// explicit instantiations live in the implementation file.
template <ExprLowerer Lowerer>
auto LowerValueRange(
    Lowerer& lowerer, WalkFrame frame, const hir::ValueRangeExpr& range)
    -> diag::Result<ValueRangeBounds>;

}  // namespace lyra::lowering::hir_to_mir
