#include "lyra/hir/reads_storage_only.hpp"

#include <variant>

#include "lyra/base/overloaded.hpp"
#include "lyra/hir/evaluation_effect.hpp"
#include "lyra/hir/operands.hpp"
#include "lyra/hir/value_ref.hpp"

namespace lyra::hir {

namespace {

// Whether evaluating `id` does nothing but read storage, every primary it
// reaches accepted by `accepts`. A pattern it matches reads nothing, being
// built of constants (LRM 12.6).
auto ReadsOnly(
    const base::Arena<Expr, ExprId>& exprs, ExprId id, const auto& accepts)
    -> bool {
  const ExprData& data = exprs.Get(id).data;
  if (EffectOf(data) != EvaluationEffect::kNone) return false;
  const auto* primary = std::get_if<PrimaryExpr>(&data);
  if (primary != nullptr && !accepts(primary->data)) return false;
  bool only = true;
  ForEachExprNamed(data, [&](ExprId named, OperandSlot) {
    only = only && ReadsOnly(exprs, named, accepts);
  });
  return only;
}

// Whether `primary` names something a body declares, which exists only from
// its declaration on (LRM 6.21). A pattern binds its identifier either in the
// expression being asked about or in a statement around it (LRM 12.6), and the
// reference alone does not say which, so every pattern binding counts. A `with`
// clause's iteration value is bound by the expression the clause sits in (LRM
// 7.12.4), so it exists wherever that expression is evaluated.
auto IsDeclaredByABody(const Primary& primary) -> bool {
  return std::visit(
      Overloaded{
          [](const ProceduralVarRef&) { return true; },
          [](const PatternVarRef&) { return true; },
          [](const IterationBindingRef&) { return false; },
          [](const IntegerLiteral&) { return false; },
          [](const StringLiteral&) { return false; },
          [](const RealLiteral&) { return false; },
          [](const NullLiteral&) { return false; },
          [](const ThisHandle&) { return false; },
          [](const RandomizedObject&) { return false; },
          [](const QueueLastIndex&) { return false; },
          [](const ClassPropertyRef&) { return false; },
          [](const StaticPropertyRef&) { return false; },
          [](const RoutedValueRef&) { return false; },
          [](const RoutedViewPlaceRef&) { return false; },
          [](const RoutedViewValueRef&) { return false; },
          [](const RoutedObjectRef&) { return false; },
          [](const ScopeArgumentRef&) { return false; },
          [](const NamespaceValueRef&) { return false; }},
      primary);
}

}  // namespace

auto ReadsStorageOnly(const base::Arena<Expr, ExprId>& exprs, ExprId id)
    -> bool {
  return ReadsOnly(exprs, id, [](const Primary&) { return true; });
}

auto ReadsElaboratedStorageOnly(
    const base::Arena<Expr, ExprId>& exprs, ExprId id) -> bool {
  return ReadsOnly(exprs, id, [](const Primary& primary) {
    return !IsDeclaredByABody(primary);
  });
}

}  // namespace lyra::hir
