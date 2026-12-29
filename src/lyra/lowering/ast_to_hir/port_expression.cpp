#include "lyra/lowering/ast_to_hir/port_expression.hpp"

#include <algorithm>
#include <cstdint>
#include <optional>
#include <utility>
#include <vector>

#include <slang/ast/Expression.h>
#include <slang/ast/Symbol.h>
#include <slang/ast/expressions/MiscExpressions.h>
#include <slang/ast/expressions/OperatorExpressions.h>
#include <slang/ast/expressions/SelectExpressions.h>
#include <slang/ast/types/Type.h>
#include <slang/numeric/ConstantValue.h>

namespace lyra::lowering::ast_to_hir {

namespace {

// Whether `select` takes the same part whenever it is evaluated: a member
// always does, and an element or a range where its index or bounds are
// constants.
auto SelectsAFixedPart(const slang::ast::Expression& select) -> bool {
  if (select.kind == slang::ast::ExpressionKind::MemberAccess) return true;
  if (const auto* element =
          select.as_if<slang::ast::ElementSelectExpression>()) {
    return SelectCoordinate(element->selector()).has_value();
  }
  const auto& range = select.as<slang::ast::RangeSelectExpression>();
  return SelectCoordinate(range.left()).has_value() &&
         SelectCoordinate(range.right()).has_value();
}

}  // namespace

auto HoldsCell(const slang::ast::Symbol& symbol) -> bool {
  return symbol.kind == slang::ast::SymbolKind::Variable ||
         symbol.kind == slang::ast::SymbolKind::Net;
}

auto SelectCoordinate(const slang::ast::Expression& bound)
    -> std::optional<std::int32_t> {
  const slang::ConstantValue* value = bound.getConstant();
  if (value == nullptr || !value->isInteger()) return std::nullopt;
  return value->integer().as<std::int32_t>();
}

auto PeelPortExpression(const slang::ast::Expression& expr)
    -> std::optional<PeeledPortExpression> {
  std::vector<const slang::ast::Expression*> steps;
  for (const slang::ast::Expression* step = &expr;;) {
    if (const auto* value = step->as_if<slang::ast::ValueExpressionBase>()) {
      return PeeledPortExpression{
          .base = &value->symbol, .steps = std::move(steps)};
    }
    if (const auto* select = step->as_if<slang::ast::ElementSelectExpression>();
        select != nullptr) {
      steps.push_back(step);
      step = &select->value();
      continue;
    }
    if (const auto* select = step->as_if<slang::ast::RangeSelectExpression>();
        select != nullptr) {
      steps.push_back(step);
      step = &select->value();
      continue;
    }
    if (const auto* select = step->as_if<slang::ast::MemberAccessExpression>();
        select != nullptr &&
        select->member.kind == slang::ast::SymbolKind::Field) {
      steps.push_back(step);
      step = &select->value();
      continue;
    }
    return std::nullopt;
  }
}

auto LeafOperands(const slang::ast::Expression& expr)
    -> std::vector<const slang::ast::Expression*> {
  if (expr.kind != slang::ast::ExpressionKind::Concatenation) return {&expr};
  std::vector<const slang::ast::Expression*> leaves;
  for (const slang::ast::Expression* operand :
       expr.as<slang::ast::ConcatenationExpression>().operands()) {
    const std::vector<const slang::ast::Expression*> inner =
        LeafOperands(*operand);
    leaves.insert(leaves.end(), inner.begin(), inner.end());
  }
  return leaves;
}

auto NamesStorage(const slang::ast::Expression& expr) -> bool {
  // A concatenation of strings (LRM 11.4.12.2) or of an array's elements (LRM
  // 10.10) is a value it makes, and no vector of the bits of its operands.
  if (expr.kind == slang::ast::ExpressionKind::Concatenation &&
      !expr.type->isIntegral()) {
    return false;
  }
  return std::ranges::all_of(
      LeafOperands(expr), [](const slang::ast::Expression* part) {
        const std::optional<PeeledPortExpression> peeled =
            PeelPortExpression(*part);
        return peeled.has_value() && HoldsCell(*peeled->base) &&
               std::ranges::all_of(
                   peeled->steps, [](const slang::ast::Expression* select) {
                     return SelectsAFixedPart(*select);
                   });
      });
}

}  // namespace lyra::lowering::ast_to_hir
