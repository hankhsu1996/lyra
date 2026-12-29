#include "lyra/lowering/hir_to_mir/expression/view_names.hpp"

#include <cstddef>
#include <expected>
#include <optional>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/interface_member_access.hpp"
#include "lyra/hir/published_modport.hpp"
#include "lyra/hir/published_scope.hpp"
#include "lyra/hir/published_target.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/concatenation.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/expression/references.hpp"
#include "lyra/lowering/hir_to_mir/expression/selects.hpp"
#include "lyra/lowering/hir_to_mir/sampled_history.hpp"
#include "lyra/lowering/hir_to_mir/sampled_places.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/unit_object_access.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

auto SignatureOf(const UnitLowerer& unit_lowerer, const ViewNameUse& use)
    -> const hir::ScopeClassSignature& {
  return unit_lowerer.Hir().scope_classes.Signature(use.scope_class);
}

// Hands `visit` each part of `place` with the place of the member it descends
// from, in the instance `use` reaches, the first part first. Where the walk
// reads sampled values, each member is one the scope whose bodies are lowered
// arms (LRM 16.5.1): the one its route names, or, through a virtual interface,
// the one every instance of the interface holds. Where it reads as of an
// earlier tick, a member reached through a virtual interface is what a history
// holds of it, and a name reached over a route is itself what one keeps.
template <typename Visit>
auto ForEachPartMember(
    ExprLowerer& lowerer, const WalkFrame& frame, const ViewNameUse& use,
    const hir::ViewDefinedPlace& place, Visit visit) -> diag::Result<void> {
  const bool sampled =
      frame.reads_as_of == ReadsAsOf::kPreponed && frame.prior_ticks.empty();
  return std::visit(
      Overloaded{
          [&](const hir::ViewPlaceRoute* route) -> diag::Result<void> {
            for (std::size_t i = 0; i < place.parts.size(); ++i) {
              if (sampled) {
                frame.SampledPlacesOfScope().Require(route->parts[i]);
              }
              visit(
                  LowerRoutedValueRefExpr(
                      lowerer.EnclosingScopeLowerer(), frame, route->parts[i]),
                  place.parts[i]);
            }
            return {};
          },
          [&](const hir::InterfaceInstanceAccessExpr* held)
              -> diag::Result<void> {
            auto object = HeldInterfaceObject(lowerer, frame, *held);
            if (!object) return std::unexpected(std::move(object.error()));
            const mir::ExprId reached = EvaluatedOnce(frame, *object);
            for (const hir::MemberProjection& part : place.parts) {
              const MemberOfEveryScope member{
                  .scope_class = use.scope_class, .member = part.member};
              if (sampled) frame.SampledPlacesOfScope().Require(member);
              auto read = HeldMemberRead(lowerer, frame, reached, member);
              if (!read) return std::unexpected(std::move(read.error()));
              visit(*std::move(read), part);
            }
            return {};
          }},
      use.reached);
}

// The value one part holds: what its member shows, then each selector of its
// path as a read takes it.
auto PartValue(
    UnitLowerer& unit_lowerer, const WalkFrame& frame, mir::Expr member,
    const hir::MemberProjection& part, hir::TypeId member_type) -> mir::Expr {
  const mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::Builder block = frame.Builder();
  // A member of an instance is no automatic variable of a body, so its cell
  // keeps a sampled value (LRM 16.5.1).
  mir::Expr value = PlaceContents(unit, frame, std::move(member), true);
  hir::TypeId receiver_type = member_type;
  for (const hir::PublishedSelector& selector : part.path) {
    value = ReadPublishedSelector(
        unit_lowerer, block, selector, receiver_type,
        block.Add(std::move(value)));
    receiver_type = hir::ProjectedTypeOf(selector);
  }
  return value;
}

}  // namespace

auto ViewNameUseOf(
    const ExprLowerer& lowerer, const hir::RoutedViewPlaceRef& reference)
    -> ViewNameUse {
  const hir::ViewPlaceRoute& route =
      lowerer.EnclosingScopeLowerer().HirScope().routes.view_places.Get(
          reference.id);
  return ViewNameUse{
      .reached = &route, .scope_class = route.scope_class, .name = route.name};
}

auto ViewNameUseOf(const ExprLowerer& lowerer, const hir::Expr& expr)
    -> std::optional<ViewNameUse> {
  if (const auto* primary = std::get_if<hir::PrimaryExpr>(&expr.data)) {
    if (const auto* place =
            std::get_if<hir::RoutedViewPlaceRef>(&primary->data)) {
      return ViewNameUseOf(lowerer, *place);
    }
    return std::nullopt;
  }
  const auto* held = std::get_if<hir::InterfaceMemberAccessExpr>(&expr.data);
  if (held == nullptr) return std::nullopt;
  const auto* name = std::get_if<hir::PublishedViewNameId>(&held->component);
  if (name == nullptr) return std::nullopt;
  return ViewNameUse{
      .reached = &held->instance,
      .scope_class = held->scope_class,
      .name = *name};
}

auto IsViewJoin(const UnitLowerer& unit_lowerer, const ViewNameUse& use)
    -> bool {
  const hir::ScopeClassSignature& scope = SignatureOf(unit_lowerer, use);
  return !scope.IsOnePlace(scope.ViewPlace(use.name));
}

auto LowerViewNameValue(
    ExprLowerer& lowerer, WalkFrame frame, const ViewNameUse& use,
    mir::TypeId result_type) -> diag::Result<mir::Expr> {
  UnitLowerer& unit_lowerer = lowerer.Owner();
  const mir::CompilationUnit& unit = unit_lowerer.Unit();
  const hir::ScopeClassSignature& scope = SignatureOf(unit_lowerer, use);
  const hir::ViewDefinedPlace& place = scope.ViewPlace(use.name);
  std::vector<mir::Expr> values;
  values.reserve(place.parts.size());
  auto reached = ForEachPartMember(
      lowerer, frame, use, place,
      [&](mir::Expr member, const hir::MemberProjection& part) {
        values.push_back(PartValue(
            unit_lowerer, frame, std::move(member), part,
            scope.members.Get(part.member).type));
      });
  if (!reached) return std::unexpected(std::move(reached.error()));
  if (scope.IsOnePlace(place)) return std::move(values.front());
  mir::Builder block = frame.Builder();
  std::vector<mir::ExprId> operands;
  operands.reserve(values.size());
  for (mir::Expr& value : values) {
    operands.push_back(block.AsValue(unit.types, block.Add(std::move(value))));
  }
  return BuildValueConversion(
      unit, block, BuildBitsJoin(unit, frame, operands), result_type);
}

auto LowerViewNameParts(
    ExprLowerer& lowerer, WalkFrame frame, const ViewNameUse& use)
    -> diag::Result<std::vector<ViewPart>> {
  UnitLowerer& unit_lowerer = lowerer.Owner();
  const hir::ScopeClassSignature& scope = SignatureOf(unit_lowerer, use);
  const hir::ViewDefinedPlace& place = scope.ViewPlace(use.name);
  mir::Builder block = frame.Builder();
  std::vector<ViewPart> parts;
  parts.reserve(place.parts.size());
  auto reached = ForEachPartMember(
      lowerer, frame, use, place,
      [&](mir::Expr member, const hir::MemberProjection& part) {
        const hir::TypeId member_type = scope.members.Get(part.member).type;
        AccessPath path{.owner = block.Add(std::move(member)), .descent = {}};
        hir::TypeId receiver_type = member_type;
        for (const hir::PublishedSelector& selector : part.path) {
          path = DescendInto(
              std::move(path),
              PublishedSelectorStep(
                  unit_lowerer, block, selector, receiver_type));
          receiver_type = hir::ProjectedTypeOf(selector);
        }
        parts.push_back(
            ViewPart{
                .place = std::move(path),
                .type = part.TypeWithin(member_type)});
      });
  if (!reached) return std::unexpected(std::move(reached.error()));
  return parts;
}

auto LowerViewNamePlace(
    ExprLowerer& lowerer, WalkFrame frame, const ViewNameUse& use)
    -> diag::Result<AccessPath> {
  if (IsViewJoin(lowerer.Owner(), use)) {
    throw InternalError(
        "LowerViewNamePlace: a name a modport joins is asked for as one place "
        "-- please report this as a bug");
  }
  auto parts = LowerViewNameParts(lowerer, frame, use);
  if (!parts) return std::unexpected(std::move(parts.error()));
  return std::move(parts->front().place);
}

}  // namespace lyra::lowering::hir_to_mir
