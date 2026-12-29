#pragma once

#include <expected>
#include <span>
#include <utility>
#include <vector>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/lowering/hir_to_mir/binding_origin.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"

namespace lyra::lowering::hir_to_mir {

// `expr` evaluated where `statement` stands and held there in a local a body
// made later reaches by capture.
inline auto EvaluatedAtStatement(
    ExprLowerer& lowerer, const hir::Expr& expr, const WalkFrame& statement)
    -> diag::Result<BindingOriginId> {
  auto value = lowerer.LowerExpr(expr, statement);
  if (!value) return std::unexpected(std::move(value.error()));
  mir::Builder at = statement.Builder();
  return DeclareSynthesizedLocal(
      lowerer.Owner(), statement,
      at.AsValue(lowerer.Owner().Unit().types, at.Add(*std::move(value))));
}

// Evaluates each of `saved` once, in order, where `statement` stands, and
// answers what a frame that names the values held binds: each of them, and what
// `statement` binds already. It is what a procedural concurrent assertion saves
// where its statement is reached (LRM 16.14.6.1), or a virtual interface one
// call or one synchronous drive names more than once.
inline auto SaveValues(
    ExprLowerer& lowerer, std::span<const hir::ExprId> saved,
    const WalkFrame& statement) -> diag::Result<std::vector<BoundExpr>> {
  std::vector<BoundExpr> values(
      statement.bound_exprs.begin(), statement.bound_exprs.end());
  for (const hir::ExprId expr : saved) {
    auto origin =
        EvaluatedAtStatement(lowerer, lowerer.HirExprs().Get(expr), statement);
    if (!origin) return std::unexpected(std::move(origin.error()));
    values.push_back(BoundExpr{.expr = expr, .origin = *origin});
  }
  return values;
}

}  // namespace lyra::lowering::hir_to_mir
