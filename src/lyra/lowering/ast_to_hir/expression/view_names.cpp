#include "lyra/lowering/ast_to_hir/expression/view_names.hpp"

#include <expected>
#include <optional>
#include <span>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include <slang/ast/HierarchicalReference.h>
#include <slang/ast/expressions/MiscExpressions.h>
#include <slang/ast/symbols/MemberSymbols.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_builders.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/published_callable.hpp"
#include "lyra/hir/published_member.hpp"
#include "lyra/hir/published_modport.hpp"
#include "lyra/hir/scope_class_id.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/subroutine_ref.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span.hpp"
#include "lyra/source/span_id.hpp"

namespace lyra::lowering::ast_to_hir {

auto PublishedViewNameOf(
    const UnitLowerer& unit_lowerer, hir::ScopeClassId scope_class,
    std::string_view modport, std::string_view name)
    -> hir::PublishedViewNameId {
  const std::optional<hir::PublishedViewNameId> published =
      unit_lowerer.Unit()
          .scope_classes.Signature(scope_class)
          .FindViewName(modport, name);
  if (!published.has_value()) {
    throw InternalError(
        "PublishedViewNameOf: an interface publishes every name each of its "
        "views defines, and the front end has refused any other");
  }
  return *published;
}

auto MakeViewValueCall(
    const UnitLowerer& unit_lowerer, hir::UnitObjectReceiver receiver,
    hir::ScopeClassId scope_class, hir::PublishedViewNameId name,
    std::span<const hir::ExprId> members, source::SpanId span) -> hir::Expr {
  const hir::ScopeClassSignature& scope =
      unit_lowerer.Unit().scope_classes.Signature(scope_class);
  const hir::PublishedCallableId evaluate = scope.ViewComputed(name).evaluate;
  return hir::Expr{
      .type = scope.callables.Get(evaluate).prototype.result_type,
      .data =
          hir::CallExpr{
              .callee =
                  hir::PublishedScopeMethodRef{
                      .receiver = std::move(receiver),
                      .scope_class = scope_class,
                      .callable = evaluate,
                      .view_name = name},
              .arguments = {members.begin(), members.end()}},
      .span = span};
}

auto LowerRoutedViewName(
    UnitLowerer& unit_lowerer, WalkFrame frame,
    const slang::ast::HierarchicalValueExpression& hve, source::Span written)
    -> diag::Result<hir::Expr> {
  // The view defining the name is the scope the port identifier is declared in
  // (LRM 25.5.4).
  const auto& selected =
      hve.symbol.getParentScope()->asSymbol().as<slang::ast::ModportSymbol>();
  // The object the view sits on is reached the way this unit reaches that
  // interface instance -- through the port a connection bound it to, upward
  // where the name's search landed above this instance, or down to an instance
  // declared here. Which of those is a fact about the object and not about the
  // name, so it is the same question a name reaching an ordinary member of that
  // instance asks.
  auto walked = unit_lowerer.RouteToScope(
      frame, *selected.getParentScope(),
      unit_lowerer.StartOf(frame, hve.symbol, hve.ref));
  if (!walked) return std::unexpected(std::move(walked.error()));
  std::optional<ScopeRoute> through = *std::move(walked);
  const auto* on = through.has_value()
                       ? std::get_if<InPublishedScope>(&through->place)
                       : nullptr;
  if (on == nullptr) {
    return NotReachedFromHere(frame.InternSpan(written), hve.symbol.name);
  }
  const hir::ScopeClassId scope_class = on->scope_class;
  const hir::PublishedViewNameId name = PublishedViewNameOf(
      unit_lowerer, scope_class, selected.name, hve.symbol.name);
  const source::SpanId span = frame.InternSpan(written);
  return std::visit(
      Overloaded{
          [&](const hir::ViewDefinedPlace& place) {
            return hir::MakeRefExpr(
                unit_lowerer.MakeRoutedViewPlaceRef(
                    frame.Current(), *through, scope_class, name, place),
                place.type, span);
          },
          [&](const hir::ViewComputedValue& computed) {
            std::vector<hir::ExprId> members;
            members.reserve(computed.reads.size());
            for (const hir::PublishedMemberId member : computed.reads) {
              members.push_back(
                  frame.Exprs().Add(unit_lowerer.MakeRoutedMemberRef(
                      frame.Current(),
                      hir::ValueRoute{
                          .base = through->base,
                          .steps = through->steps,
                          .leaf = unit_lowerer.PublishedMemberLeafOf(
                              scope_class, member)},
                      span)));
            }
            return MakeViewValueCall(
                unit_lowerer,
                unit_lowerer.MakeRoutedObjectRef(
                    frame.Current(), *through,
                    unit_lowerer.ScopeClassTypeOf(scope_class)),
                scope_class, name, members, span);
          }},
      unit_lowerer.Unit().scope_classes.Signature(scope_class).ViewName(name));
}

}  // namespace lyra::lowering::ast_to_hir
