#include "lyra/lowering/ast_to_hir/expression/operators.hpp"

#include <expected>
#include <utility>

#include <slang/ast/Compilation.h>
#include <slang/ast/Expression.h>
#include <slang/ast/Scope.h>
#include <slang/ast/expressions/ConversionExpression.h>
#include <slang/ast/expressions/MiscExpressions.h>
#include <slang/ast/expressions/OperatorExpressions.h>
#include <slang/ast/statements/ConditionalStatements.h>
#include <slang/ast/types/Type.h>
#include <slang/numeric/SVInt.h>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/frontend/slang_source_span.hpp"
#include "lyra/hir/conversion.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_builders.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/hir/unary_op.hpp"
#include "lyra/lowering/ast_to_hir/expression/expr_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/expression/slang_atoms.hpp"
#include "lyra/lowering/ast_to_hir/integral_constant.hpp"
#include "lyra/lowering/ast_to_hir/pattern.hpp"
#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

auto IsNull(const hir::TypePool& types, hir::TypeId type) -> bool {
  return types.Get(type).Is<hir::NullType>();
}

// Whether `op` compares its operands for equality, the comparisons LRM 6.14,
// 8.4, 11.4.6 and 25.9 admit `null` to.
auto ComparesForEquality(slang::ast::BinaryOperator op) -> bool {
  using slang::ast::BinaryOperator;
  return op == BinaryOperator::Equality || op == BinaryOperator::Inequality ||
         op == BinaryOperator::CaseEquality ||
         op == BinaryOperator::CaseInequality ||
         op == BinaryOperator::WildcardEquality ||
         op == BinaryOperator::WildcardInequality;
}

// Whether the types two type references refer to match, which is what the two
// being equal means (LRM 6.23, 6.22.1).
auto ReferredTypesMatch(
    const slang::ast::Expression& lhs, const slang::ast::Expression& rhs)
    -> bool {
  return lhs.as<slang::ast::TypeReferenceExpression>().targetType.isMatching(
      rhs.as<slang::ast::TypeReferenceExpression>().targetType);
}

auto MakeBitLiteral(
    const ExprLowerer& lowerer, const WalkFrame& frame, bool value,
    source::Span span) -> hir::Expr {
  return MakeIntegralLiteralExpr(
      slang::SVInt(1, value ? 1 : 0, false),
      lowerer.Owner().Unit().builtins.scalar_bit, frame.InternSpan(span));
}

}  // namespace

auto NullAsTypeOf(
    const hir::TypePool& types, const WalkFrame& frame, hir::ExprId operand,
    hir::TypeId type) -> hir::ExprId {
  const hir::Expr& expr = frame.Exprs().Get(operand);
  if (!IsNull(types, expr.type) || IsNull(types, type)) {
    return operand;
  }
  return frame.Exprs().Add(
      hir::MakeImplicitConversionExpr(operand, type, expr.span));
}

auto ComparandsOf(
    const hir::TypePool& types, const WalkFrame& frame, hir::ExprId lhs,
    hir::ExprId rhs) -> Comparands {
  const hir::TypeId lhs_type = frame.Exprs().Get(lhs).type;
  const hir::TypeId rhs_type = frame.Exprs().Get(rhs).type;
  if (IsNull(types, lhs_type) && IsNull(types, rhs_type)) {
    const hir::TypeId chandle = types.Intern(hir::Type{hir::ChandleType{}});
    return Comparands{
        .lhs = NullAsTypeOf(types, frame, lhs, chandle),
        .rhs = NullAsTypeOf(types, frame, rhs, chandle)};
  }
  return Comparands{
      .lhs = NullAsTypeOf(types, frame, lhs, rhs_type),
      .rhs = NullAsTypeOf(types, frame, rhs, lhs_type)};
}

auto LowerConversionExpr(
    ExprLowerer& lowerer, WalkFrame frame,
    const slang::ast::ConversionExpression& conv, source::Span span)
    -> diag::Result<hir::Expr> {
  const hir::ConversionKind kind = LowerConversionKind(conv);
  auto operand_or = lowerer.LowerExpr(
      conv.operand(), kind == hir::ConversionKind::kConstCast
                          ? frame.ReadingCurrentValues()
                          : frame);
  if (!operand_or) return std::unexpected(std::move(operand_or.error()));
  const hir::ExprId operand_id = frame.Exprs().Add(*std::move(operand_or));
  auto type_id = lowerer.Owner().InternExpressionType(conv, span);
  if (!type_id) return std::unexpected(std::move(type_id.error()));
  return hir::Expr{
      .type = *type_id,
      .data =
          hir::ConversionExpr{
              .kind = kind,
              .operand = operand_id,
          },
      .span = frame.InternSpan(span),
  };
}

auto LowerUnaryExpr(
    ExprLowerer& lowerer, WalkFrame frame,
    const slang::ast::UnaryExpression& un, source::Span span)
    -> diag::Result<hir::Expr> {
  const hir::UnaryOp op = LowerUnaryOp(un.op);
  auto operand_or = lowerer.LowerExpr(un.operand(), frame);
  if (!operand_or) return std::unexpected(std::move(operand_or.error()));
  const hir::ExprId operand_id = frame.Exprs().Add(*std::move(operand_or));
  auto type_id = lowerer.Owner().InternExpressionType(un, span);
  if (!type_id) return std::unexpected(std::move(type_id.error()));
  return hir::Expr{
      .type = *type_id,
      .data = hir::UnaryExpr{.op = op, .operand = operand_id},
      .span = frame.InternSpan(span),
  };
}

auto LowerBinaryExpr(
    ExprLowerer& lowerer, WalkFrame frame,
    const slang::ast::BinaryExpression& bin, source::Span span)
    -> diag::Result<hir::Expr> {
  if (bin.left().type->isTypeRefType()) {
    const bool asks_whether_equal =
        bin.op == slang::ast::BinaryOperator::Equality ||
        bin.op == slang::ast::BinaryOperator::CaseEquality;
    return MakeBitLiteral(
        lowerer, frame,
        ReferredTypesMatch(bin.left(), bin.right()) == asks_whether_equal,
        span);
  }
  auto lhs_or = lowerer.LowerExpr(bin.left(), frame);
  if (!lhs_or) return std::unexpected(std::move(lhs_or.error()));
  const hir::ExprId lhs_id = frame.Exprs().Add(*std::move(lhs_or));
  auto rhs_or = lowerer.LowerExpr(bin.right(), frame);
  if (!rhs_or) return std::unexpected(std::move(rhs_or.error()));
  const hir::ExprId rhs_id = frame.Exprs().Add(*std::move(rhs_or));
  const Comparands operands =
      ComparesForEquality(bin.op)
          ? ComparandsOf(lowerer.Owner().Unit().types, frame, lhs_id, rhs_id)
          : Comparands{.lhs = lhs_id, .rhs = rhs_id};
  auto type_id = lowerer.Owner().InternExpressionType(bin, span);
  if (!type_id) return std::unexpected(std::move(type_id.error()));
  return hir::Expr{
      .type = *type_id,
      .data =
          hir::BinaryExpr{
              .op = LowerBinaryOp(bin.op),
              .lhs = operands.lhs,
              .rhs = operands.rhs,
          },
      .span = frame.InternSpan(span),
  };
}

auto LowerCaseOperand(
    ExprLowerer& lowerer, WalkFrame frame,
    const slang::ast::Expression& selector,
    const slang::ast::Expression& operand) -> diag::Result<hir::Expr> {
  if (selector.type->isTypeRefType()) {
    return MakeBitLiteral(
        lowerer, frame, ReferredTypesMatch(selector, operand),
        frontend::SpanOf(operand.sourceRange));
  }
  return lowerer.LowerExpr(operand, frame);
}

auto LowerConditionalExpr(
    ExprLowerer& lowerer, WalkFrame frame,
    const slang::ast::ConditionalExpression& cond, source::Span span)
    -> diag::Result<hir::Expr> {
  auto clauses_or = LowerConditionClauses(lowerer, frame, cond.conditions);
  if (!clauses_or) return std::unexpected(std::move(clauses_or.error()));
  auto then_or = lowerer.LowerExpr(cond.left(), frame);
  if (!then_or) return std::unexpected(std::move(then_or.error()));
  auto else_or = lowerer.LowerExpr(cond.right(), frame);
  if (!else_or) return std::unexpected(std::move(else_or.error()));
  auto type_id = lowerer.Owner().InternExpressionType(cond, span);
  if (!type_id) return std::unexpected(std::move(type_id.error()));
  const hir::TypePool& types = lowerer.Owner().Unit().types;
  const hir::ExprId then_id = NullAsTypeOf(
      types, frame, frame.Exprs().Add(*std::move(then_or)), *type_id);
  const hir::ExprId else_id = NullAsTypeOf(
      types, frame, frame.Exprs().Add(*std::move(else_or)), *type_id);
  return hir::Expr{
      .type = *type_id,
      .data =
          hir::ConditionalExpr{
              .conditions = *std::move(clauses_or),
              .then_value = then_id,
              .else_value = else_id,
          },
      .span = frame.InternSpan(span),
  };
}

}  // namespace lyra::lowering::ast_to_hir
