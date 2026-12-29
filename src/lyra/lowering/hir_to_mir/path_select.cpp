#include "lyra/lowering/hir_to_mir/path_select.hpp"

#include <expected>
#include <utility>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/value_operations.hpp"

namespace lyra::lowering::hir_to_mir {

auto EvaluateSelectsIn(ExprLowerer& lowerer, const WalkFrame& frame)
    -> SelectEvaluator {
  return [&lowerer, frame](hir::ExprId position) -> diag::Result<mir::ExprId> {
    auto lowered = lowerer.LowerExpr(lowerer.HirExprs().Get(position), frame);
    if (!lowered) return std::unexpected(std::move(lowered.error()));
    mir::Builder block = frame.Builder();
    return mir::BuildToInt64Call(
        lowerer.Owner().Unit(), block, block.Add(*std::move(lowered)));
  };
}

}  // namespace lyra::lowering::hir_to_mir
