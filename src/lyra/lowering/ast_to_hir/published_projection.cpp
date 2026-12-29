#include "lyra/lowering/ast_to_hir/published_projection.hpp"

#include <cstdint>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_builders.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/published_target.hpp"
#include "lyra/hir/range_bounds.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/hir/unit_signature.hpp"
#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"
#include "lyra/source/span_id.hpp"

namespace lyra::lowering::ast_to_hir {

auto ImportPublishedPath(
    UnitLowerer& unit_lowerer, const hir::UnitSignature& signature,
    std::span<const hir::PublishedSelector> path)
    -> std::vector<hir::PublishedSelector> {
  std::vector<hir::PublishedSelector> imported(path.begin(), path.end());
  for (hir::PublishedSelector& step : imported) {
    std::visit(
        [&](auto& selector) {
          selector.projected_type = unit_lowerer.ImportSignatureType(
              signature, selector.projected_type);
        },
        step);
  }
  return imported;
}

auto JoinPublishedParts(
    base::Arena<hir::Expr, hir::ExprId>& exprs, hir::TypeId type,
    std::vector<hir::ExprId> parts, source::SpanId span) -> hir::ExprId {
  if (parts.size() == 1 && exprs.Get(parts.front()).type == type) {
    return parts.front();
  }
  return exprs.Add(
      hir::Expr{
          .type = type,
          .data = hir::ConcatExpr{.operands = std::move(parts)},
          .span = span});
}

auto ProjectPublishedPath(
    base::Arena<hir::Expr, hir::ExprId>& exprs, hir::TypeId int_type,
    std::span<const hir::PublishedSelector> path, hir::Expr base,
    source::SpanId span) -> hir::Expr {
  const auto coordinate = [&](std::int32_t value) {
    return exprs.Add(hir::MakeIntLiteral(value, int_type, span));
  };
  hir::Expr reached = std::move(base);
  for (const hir::PublishedSelector& step : path) {
    const hir::ExprId under = exprs.Add(std::move(reached));
    hir::ExprData data = std::visit(
        Overloaded{
            [&](const hir::PublishedElementSelector& element) -> hir::ExprData {
              return hir::ElementSelectExpr{
                  .base_value = under, .index = coordinate(element.index)};
            },
            [&](const hir::PublishedSliceSelector& slice) -> hir::ExprData {
              return hir::RangeSelectExpr{
                  .base_value = under,
                  .bounds = std::visit(
                      Overloaded{
                          [&](const hir::PublishedConstantRange& range)
                              -> hir::RangeBounds {
                            return hir::RangeConstantBounds{
                                .left_bound = coordinate(range.left),
                                .right_bound = coordinate(range.right)};
                          },
                          [&](const hir::PublishedIndexedUpRange& range)
                              -> hir::RangeBounds {
                            return hir::RangeIndexedUpBounds{
                                .base_index = coordinate(range.base),
                                .width = coordinate(range.width)};
                          },
                          [&](const hir::PublishedIndexedDownRange& range)
                              -> hir::RangeBounds {
                            return hir::RangeIndexedDownBounds{
                                .base_index = coordinate(range.base),
                                .width = coordinate(range.width)};
                          }},
                      slice.range)};
            },
            [&](const hir::PublishedFieldSelector& field) -> hir::ExprData {
              return hir::MemberAccessExpr{
                  .base_value = under, .field_index = field.index};
            }},
        step);
    reached = hir::Expr{
        .type = hir::ProjectedTypeOf(step),
        .data = std::move(data),
        .span = span};
  }
  return reached;
}

}  // namespace lyra::lowering::ast_to_hir
