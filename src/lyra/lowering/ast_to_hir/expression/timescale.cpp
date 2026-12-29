#include "lyra/lowering/ast_to_hir/expression/timescale.hpp"

#include <cstdint>
#include <expected>
#include <optional>
#include <string>
#include <utility>
#include <variant>

#include <slang/ast/HierarchicalReference.h>
#include <slang/ast/Scope.h>
#include <slang/ast/Symbol.h>
#include <slang/ast/SystemSubroutine.h>
#include <slang/ast/expressions/CallExpression.h>
#include <slang/ast/expressions/MiscExpressions.h>
#include <slang/ast/symbols/CompilationUnitSymbols.h>
#include <slang/ast/symbols/InstanceSymbols.h>
#include <slang/numeric/SVInt.h>
#include <slang/numeric/Time.h>
#include <slang/parsing/KnownSystemName.h>

#include "lyra/base/diag_message.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/time.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/constant_value.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/subroutine_ref.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/lowering/ast_to_hir/constant_value.hpp"
#include "lyra/lowering/ast_to_hir/expression/references.hpp"
#include "lyra/lowering/ast_to_hir/integral_constant.hpp"
#include "lyra/lowering/ast_to_hir/time_resolution.hpp"
#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/system_subroutine.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

using slang::parsing::KnownSystemName;

// The design element a timescale call is about, as `$printtimescale` names it
// in its line (LRM 20.4.2): an instance by the path a run gives it, which one
// compiled body cannot know for every instance it serves, and anything else
// by the name the elaboration settles.
using NamedElement =
    std::variant<const slang::ast::ArbitrarySymbolExpression*, std::string>;

struct NamedTimeScale {
  NamedElement element;
  slang::TimeScale scale;
};

// Whether the path a name took to `named` starts where no placement of the
// instance `call` is written in can move it, so every instance that code
// serves reaches an element of the same definition: at something that instance
// declares, wherever in it the call stands; at the instance itself, named by
// its module's name (LRM 23.8), whose own text then fixes every step; or at
// `$root`, whose next step names a top-level instance, which takes its
// module's name (LRM 23.3.1).
auto StartsWhereNoPlacementMovesIt(
    const slang::ast::CallExpression::SystemCallInfo& info,
    const slang::ast::ArbitrarySymbolExpression& named) -> bool {
  const slang::ast::InstanceBodySymbol* calling =
      info.scope->getContainingInstance();
  if (calling == nullptr) return false;
  const slang::ast::Symbol& first = named.hierRef.path.empty()
                                        ? *named.symbol
                                        : *named.hierRef.path.front().symbol;
  if (first.as_if<slang::ast::RootSymbol>() != nullptr) return true;
  if (const auto* itself = first.as_if<slang::ast::InstanceSymbol>();
      itself != nullptr && &itself->body == calling) {
    return true;
  }
  const slang::ast::Scope* declared_in = first.getParentScope();
  return declared_in != nullptr &&
         declared_in->getContainingInstance() == calling;
}

// The element a timescale function or task names and the time unit and
// precision its declaration states (LRM 20.4.1, 20.4.2): the design element the
// call is written in where it names none, `$unit`, or an instance named by a
// path starting where no placement of the calling instance moves it. Every
// elaboration of the unit the call is compiled in reaches the same definition
// for each, so all of them answer alike. A scope that states none has the
// default.
//
// `$root` alone answers the finest precision of the whole design (LRM 3.14.3).
// A path starting with a top-level instance's name, or searching upward by the
// name of an instance or a module above (LRM 23.3.1, 23.8), can reach a scope
// of that name nearer the calling instance in one placement than in another,
// so each is read where the run knows it, which is not yet supported.
auto TimeScaleNamedBy(
    const UnitLowerer& unit_lowerer, const slang::ast::CallExpression& call,
    source::SpanId span) -> diag::Result<NamedTimeScale> {
  const auto& info =
      std::get<slang::ast::CallExpression::SystemCallInfo>(call.subroutine);
  if (call.arguments().empty()) {
    return NamedTimeScale{
        .element = unit_lowerer.Unit().source_name,
        .scale = info.scope->getTimeScale().value_or(slang::TimeScale{})};
  }
  const auto& named =
      call.arguments().front()->as<slang::ast::ArbitrarySymbolExpression>();
  if (const auto* unit =
          named.symbol->as_if<slang::ast::CompilationUnitSymbol>()) {
    return NamedTimeScale{
        .element = "$unit",
        .scale = unit->timeScale.value_or(slang::TimeScale{})};
  }
  const auto* instance = named.symbol->as_if<slang::ast::InstanceSymbol>();
  if (instance != nullptr && StartsWhereNoPlacementMovesIt(info, named)) {
    return NamedTimeScale{
        .element = &named,
        .scale = instance->body.getTimeScale().value_or(slang::TimeScale{})};
  }
  if (instance != nullptr ||
      named.symbol->as_if<slang::ast::RootSymbol>() != nullptr) {
    return std::unexpected(
        diag::Make(
            span, diag::DiagCode::kUnsupportedSubroutineArgument,
            base::DiagMessage(
                "'{}' naming '$root', or an instance by a path that starts "
                "with a top-level instance's name or searches upward, is not "
                "yet supported",
                call.getSubroutineName()))
            .WithNote(
                "name the instance by a path from '$root' or from the "
                "instance the call is in"));
  }
  throw InternalError(
      "LowerTimescaleCall: the front end binds a timescale argument to an "
      "instance, `$unit` or `$root`");
}

// `$timeunit` or `$timeprecision` as the power of ten its element's declaration
// states (Table 20-2), in every context alike (LRM 11.2.1).
auto LowerTimescaleQuery(
    UnitLowerer& unit_lowerer, const WalkFrame& frame,
    const slang::ast::CallExpression& call, bool unit, source::Span span)
    -> diag::Result<hir::Expr> {
  auto named = TimeScaleNamedBy(unit_lowerer, call, frame.InternSpan(span));
  if (!named) return std::unexpected(std::move(named.error()));
  const TimeResolution resolution = ResolveTimeResolution(named->scale);
  const std::int8_t power =
      unit ? resolution.unit_power : resolution.precision_power;
  auto type_id = unit_lowerer.InternExpressionType(call, span);
  if (!type_id) return std::unexpected(std::move(type_id.error()));
  return MakeConstantValueExpr(
      hir::ConstantValue{
          .data = LowerSVIntToIntegralConstant(
              slang::SVInt(32, static_cast<std::uint64_t>(power), true))},
      *type_id, frame.InternSpan(span));
}

// `$printtimescale` as the write of its line (LRM 20.4.2), handed the element
// it names and the unit and precision the elaboration settles for it.
auto LowerPrintTimescale(
    UnitLowerer& unit_lowerer, WalkFrame frame,
    const slang::ast::CallExpression& call, source::Span span)
    -> diag::Result<hir::Expr> {
  auto named = TimeScaleNamedBy(unit_lowerer, call, frame.InternSpan(span));
  if (!named) return std::unexpected(std::move(named.error()));
  const hir::TypeId string_type =
      unit_lowerer.Unit().types.Intern(hir::Type{hir::StringType{}});
  const auto text = [&](std::string value) {
    return MakeConstantValueExpr(
        hir::ConstantValue{.data = std::move(value)}, string_type,
        frame.InternSpan(span));
  };
  auto element = std::visit(
      Overloaded{
          [&](const slang::ast::ArbitrarySymbolExpression* instance) {
            return LowerArbitrarySymbol(unit_lowerer, frame, *instance, span);
          },
          [&](const std::string& name) -> diag::Result<hir::Expr> {
            return text(name);
          }},
      named->element);
  if (!element) return std::unexpected(std::move(element.error()));
  auto type_id = unit_lowerer.InternExpressionType(call, span);
  if (!type_id) return std::unexpected(std::move(type_id.error()));
  const auto* desc = support::FindSystemSubroutine(call.getSubroutineName());
  if (desc == nullptr) {
    throw InternalError(
        "LowerTimescaleCall: `$printtimescale` is in the system subroutine "
        "registry");
  }
  return hir::Expr{
      .type = *type_id,
      .data =
          hir::CallExpr{
              .callee = hir::SystemSubroutineRef{.id = desc->id},
              .arguments =
                  {frame.Exprs().Add(*std::move(element)),
                   frame.Exprs().Add(text(named->scale.toString()))}},
      .span = frame.InternSpan(span),
  };
}

}  // namespace

auto LowerTimescaleCall(
    UnitLowerer& unit_lowerer, WalkFrame frame,
    const slang::ast::CallExpression& call, source::Span span)
    -> diag::Result<std::optional<hir::Expr>> {
  if (!call.isSystemCall()) return std::optional<hir::Expr>{};
  const KnownSystemName known =
      std::get<slang::ast::CallExpression::SystemCallInfo>(call.subroutine)
          .subroutine->knownNameId;
  const bool queries = known == KnownSystemName::TimeUnit ||
                       known == KnownSystemName::TimePrecision;
  if (!queries && known != KnownSystemName::PrintTimeScale) {
    return std::optional<hir::Expr>{};
  }
  auto lowered = queries ? LowerTimescaleQuery(
                               unit_lowerer, frame, call,
                               known == KnownSystemName::TimeUnit, span)
                         : LowerPrintTimescale(unit_lowerer, frame, call, span);
  if (!lowered) return std::unexpected(std::move(lowered.error()));
  return std::optional<hir::Expr>{*std::move(lowered)};
}

}  // namespace lyra::lowering::ast_to_hir
