#include "lyra/hir/place.hpp"

#include <optional>
#include <utility>
#include <variant>

#include "lyra/base/arena.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/interface_member_access.hpp"

namespace lyra::hir {

auto HandleBeforeConversion(
    const base::Arena<Expr, ExprId>& exprs, ExprId handle) -> ExprId {
  while (const auto* conversion =
             std::get_if<ConversionExpr>(&exprs.Get(handle).data)) {
    handle = conversion->operand;
  }
  return handle;
}

auto ProjectionOf(const base::Arena<Expr, ExprId>& exprs, ExprId id)
    -> std::optional<Projection> {
  const ExprData& data = exprs.Get(id).data;
  if (const auto* e = std::get_if<ElementSelectExpr>(&data)) {
    return Projection{
        .select = id,
        .from = e->base_value,
        .kind = IndexProjection{.index = e->index}};
  }
  if (const auto* e = std::get_if<RangeSelectExpr>(&data)) {
    return Projection{
        .select = id,
        .from = e->base_value,
        .kind = SubsliceProjection{.bounds = e->bounds}};
  }
  if (const auto* e = std::get_if<MemberAccessExpr>(&data)) {
    return Projection{
        .select = id,
        .from = e->base_value,
        .kind = FieldProjection{.field = e->field_index}};
  }
  if (const auto* e = std::get_if<ClassPropertyAccessExpr>(&data)) {
    return Projection{
        .select = id,
        .from = HandleBeforeConversion(exprs, e->base_value),
        .kind = PropertyProjection{.property = e->target}};
  }
  if (const auto* e = std::get_if<InterfaceMemberAccessExpr>(&data)) {
    return Projection{
        .select = id,
        .from = e->instance.handle,
        .kind = InterfaceComponentProjection{}};
  }
  return std::nullopt;
}

// The selects are peeled from the outermost in. A static member names a
// declaration rather than a part of the value it is named through, so the
// place begins from the member and the walk ends there.
auto PlaceOf(const base::Arena<Expr, ExprId>& exprs, ExprId id) -> Place {
  Place place{.base = id, .projections = {}, .ignored = std::nullopt};
  while (true) {
    if (const auto* e =
            std::get_if<StaticMemberAccessExpr>(&exprs.Get(place.base).data)) {
      place.ignored = e->base_value;
      place.base = e->member;
      return place;
    }
    std::optional<Projection> projection = ProjectionOf(exprs, place.base);
    if (!projection.has_value()) {
      return place;
    }
    place.base = projection->from;
    place.projections.push_back(*std::move(projection));
  }
}

}  // namespace lyra::hir
