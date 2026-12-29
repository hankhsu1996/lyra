#include "lyra/lowering/ast_to_hir/constant_value.hpp"

#include <cstddef>
#include <expected>
#include <utility>
#include <vector>

#include <slang/ast/symbols/ParameterSymbols.h>
#include <slang/ast/symbols/ValueSymbol.h>
#include <slang/ast/symbols/VariableSymbols.h>
#include <slang/ast/types/AllTypes.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/constant_value.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/real_bits.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/ast_to_hir/integral_constant.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span.hpp"
#include "lyra/source/span_id.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

// The type of the part at `index` of a value of `type` made of parts: a
// fixed-size array's element, or a structure's member.
auto PartType(const slang::ast::Type& type, std::size_t index)
    -> const slang::ast::Type& {
  if (type.isUnpackedArray()) {
    return *type.getArrayElementType();
  }
  if (const auto* structure = type.as_if<slang::ast::UnpackedStructType>()) {
    return structure->fields[index]->getType();
  }
  throw InternalError(
      "MakeConstantValue: the front end settled a value of parts at a type "
      "that places none -- please report this as a bug");
}

}  // namespace

auto DeclaredConstant(const slang::ast::Symbol& symbol)
    -> const slang::ast::ValueSymbol* {
  if (const auto* param = symbol.as_if<slang::ast::ParameterSymbol>()) {
    return param;
  }
  return symbol.as_if<slang::ast::SpecparamSymbol>();
}

auto SettledValueOf(const slang::ast::ValueSymbol& constant)
    -> const slang::ConstantValue& {
  if (const auto* specparam = constant.as_if<slang::ast::SpecparamSymbol>()) {
    return specparam->getValue();
  }
  return constant.as<slang::ast::ParameterSymbol>().getValue();
}

auto MakeConstantValue(
    const slang::ConstantValue& cv, const slang::ast::Type& type,
    source::SpanId span) -> diag::Result<hir::ConstantValue> {
  const slang::ast::Type& held = type.getCanonicalType();
  // A settled value is lowered as data or as its parts composed, and an array
  // with no size of its own is neither: a construction settles its size.
  if (held.isDynamicallySizedArray()) {
    return diag::Fail(
        span, diag::DiagCode::kUnsupportedExpressionForm,
        "a constant holding a dynamic array, a queue or an associative array "
        "is not yet supported");
  }
  if (cv.isInteger()) {
    return hir::ConstantValue{
        .data = LowerSVIntToIntegralConstant(cv.integer())};
  }
  if (cv.isReal()) {
    return hir::ConstantValue{.data = hir::RealBits::Of(cv.real())};
  }
  if (cv.isShortReal()) {
    return hir::ConstantValue{
        .data = hir::RealBits::Of(static_cast<double>(cv.shortReal()))};
  }
  if (cv.isString()) {
    return hir::ConstantValue{.data = cv.str()};
  }
  if (cv.isUnpacked()) {
    const auto elements = cv.elements();
    std::vector<hir::ConstantValue> components;
    components.reserve(elements.size());
    for (std::size_t i = 0; i < elements.size(); ++i) {
      auto component = MakeConstantValue(elements[i], PartType(held, i), span);
      if (!component) return std::unexpected(std::move(component.error()));
      components.push_back(*std::move(component));
    }
    return hir::ConstantValue{.data = std::move(components)};
  }
  return diag::Fail(
      span, diag::DiagCode::kUnsupportedExpressionForm,
      "a constant of this type is not yet supported");
}

auto MakeConstantValueExpr(
    const WalkFrame& frame, const slang::ConstantValue& cv,
    const slang::ast::Type& value_type, hir::TypeId type, source::Span written)
    -> diag::Result<hir::Expr> {
  const source::SpanId span = frame.InternSpan(written);
  auto value = MakeConstantValue(cv, value_type, span);
  if (!value) return std::unexpected(std::move(value.error()));
  return MakeConstantValueExpr(*std::move(value), type, span);
}

auto MakeConstantValueExpr(
    hir::ConstantValue value, hir::TypeId type, source::SpanId span)
    -> hir::Expr {
  return hir::Expr{
      .type = type,
      .data = hir::ConstantExpr{.value = std::move(value)},
      .span = span};
}

}  // namespace lyra::lowering::ast_to_hir
