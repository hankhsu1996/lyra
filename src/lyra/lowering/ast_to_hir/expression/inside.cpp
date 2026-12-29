#include "lyra/lowering/ast_to_hir/expression/inside.hpp"

#include <expected>
#include <utility>
#include <vector>

#include <slang/ast/Expression.h>
#include <slang/ast/expressions/OperatorExpressions.h>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/ast_to_hir/expression/expr_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/expression/operators.hpp"
#include "lyra/lowering/ast_to_hir/process_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/structural_scope_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span.hpp"

namespace lyra::lowering::ast_to_hir {

template <ExprLowerer Lowerer>
auto LowerInsideExpr(
    Lowerer& lowerer, WalkFrame frame, const slang::ast::InsideExpression& in,
    source::Span span) -> diag::Result<hir::Expr> {
  auto lhs_or = lowerer.LowerExpr(in.left(), frame);
  if (!lhs_or) return std::unexpected(std::move(lhs_or.error()));
  const hir::ExprId lhs_id = frame.Exprs().Add(*std::move(lhs_or));

  const hir::TypePool& types = lowerer.Owner().Unit().types;
  const hir::TypeId lhs_type = frame.Exprs().Get(lhs_id).type;
  std::vector<hir::ExprId> items;
  items.reserve(in.rangeList().size());
  for (const auto* item : in.rangeList()) {
    auto item_or = lowerer.LowerExpr(*item, frame);
    if (!item_or) return std::unexpected(std::move(item_or.error()));
    items.push_back(NullAsTypeOf(
        types, frame, frame.Exprs().Add(*std::move(item_or)), lhs_type));
  }

  auto type_id = lowerer.Owner().InternExpressionType(in, span);
  if (!type_id) return std::unexpected(std::move(type_id.error()));
  return hir::Expr{
      .type = *type_id,
      .data = hir::InsideExpr{.lhs = lhs_id, .items = std::move(items)},
      .span = frame.InternSpan(span),
  };
}

template auto LowerInsideExpr(
    ProcessLowerer& lowerer, WalkFrame frame,
    const slang::ast::InsideExpression& in, source::Span span)
    -> diag::Result<hir::Expr>;
template auto LowerInsideExpr(
    StructuralScopeLowerer& lowerer, WalkFrame frame,
    const slang::ast::InsideExpression& in, source::Span span)
    -> diag::Result<hir::Expr>;

}  // namespace lyra::lowering::ast_to_hir
