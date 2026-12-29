#include "lyra/hir/reads_storage_only.hpp"

#include <utility>
#include <variant>

#include "lyra/base/arena.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/conversion.hpp"
#include "lyra/hir/evaluation_effect.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/operands.hpp"
#include "lyra/hir/primary.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/hir/value_ref.hpp"

namespace lyra::hir {

namespace {

// Whether `conversion` to `type` may meet a value the type cannot take. A
// conversion of a stream of bits counts whatever its sizes: taking one that
// always fits for one that may not only leaves the evaluation to the process.
auto MayNotFit(
    const CompilationUnit& unit, const base::Arena<Expr, ExprId>& exprs,
    const ConversionExpr& conversion, TypeId type) -> bool {
  switch (conversion.kind) {
    case ConversionKind::kStreamingConcat:
    case ConversionKind::kBitstreamCast:
      return true;
    // An array assigned to one of a fixed size holds as many elements as it
    // (LRM 7.6), where text is cut or filled to the size (LRM 5.9).
    case ConversionKind::kImplicit:
    case ConversionKind::kPropagated:
    case ConversionKind::kExplicit: {
      const Type& from = unit.types.Get(exprs.Get(conversion.operand).type);
      return unit.types.Get(type).Is<UnpackedArrayType>() &&
             !from.Is<UnpackedArrayType>() &&
             from.ContainerElementType().has_value();
    }
    case ConversionKind::kConstCast:
    case ConversionKind::kCondition:
      return false;
  }
  std::unreachable();
}

// Whether evaluating `expr`, its operands set aside, may fail as the design
// runs.
auto MayFail(
    const CompilationUnit& unit, const base::Arena<Expr, ExprId>& exprs,
    const Expr& expr) -> bool {
  if (const auto* member = std::get_if<MemberAccessExpr>(&expr.data)) {
    const Type& of = unit.types.Get(exprs.Get(member->base_value).type);
    if (const auto* overlay = of.As<UnpackedUnionType>()) {
      return unit.DefinitionOf(*overlay).tagged;
    }
    const auto* overlay = of.As<PackedUnionType>();
    return overlay != nullptr && overlay->tagged;
  }
  const auto* conversion = std::get_if<ConversionExpr>(&expr.data);
  return conversion != nullptr &&
         MayNotFit(unit, exprs, *conversion, expr.type);
}

// Whether evaluating `id` does nothing but read storage or fail, every
// expression it is made of accepted by `accepts`. A pattern it matches reads
// nothing, being built of constants (LRM 12.6).
auto ReadsOnly(
    const base::Arena<Expr, ExprId>& exprs, ExprId id, const auto& accepts)
    -> bool {
  const Expr& expr = exprs.Get(id);
  if (EffectOf(expr.data) != EvaluationEffect::kNone || !accepts(expr)) {
    return false;
  }
  bool only = true;
  ForEachExprNamed(expr.data, [&](ExprId named, OperandSlot) {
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

auto ReadsStorageOnly(
    const CompilationUnit& unit, const base::Arena<Expr, ExprId>& exprs,
    ExprId id) -> bool {
  return ReadsOnly(
      exprs, id, [&](const Expr& expr) { return !MayFail(unit, exprs, expr); });
}

auto ReadsStorageOrFails(const base::Arena<Expr, ExprId>& exprs, ExprId id)
    -> bool {
  return ReadsOnly(exprs, id, [](const Expr&) { return true; });
}

auto ReadsElaboratedStorageOnly(
    const CompilationUnit& unit, const base::Arena<Expr, ExprId>& exprs,
    ExprId id) -> bool {
  return ReadsOnly(exprs, id, [&](const Expr& expr) {
    const auto* primary = std::get_if<PrimaryExpr>(&expr.data);
    return !MayFail(unit, exprs, expr) &&
           (primary == nullptr || !IsDeclaredByABody(primary->data));
  });
}

}  // namespace lyra::hir
