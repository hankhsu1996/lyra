#pragma once

// Lowering of unary, binary, conditional, and conversion expressions
// (LRM 11.4 operators).

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/ast_to_hir/expression/expr_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span.hpp"

namespace slang::ast {
class BinaryExpression;
class ConditionalExpression;
class ConversionExpression;
class Expression;
class UnaryExpression;
}  // namespace slang::ast

namespace lyra::lowering::ast_to_hir {

auto LowerUnaryExpr(
    ExprLowerer& lowerer, WalkFrame frame,
    const slang::ast::UnaryExpression& un, source::Span span)
    -> diag::Result<hir::Expr>;
auto LowerBinaryExpr(
    ExprLowerer& lowerer, WalkFrame frame,
    const slang::ast::BinaryExpression& bin, source::Span span)
    -> diag::Result<hir::Expr>;
auto LowerConditionalExpr(
    ExprLowerer& lowerer, WalkFrame frame,
    const slang::ast::ConditionalExpression& cond, source::Span span)
    -> diag::Result<hir::Expr>;

// `operand` as a value of `type`: a `null` converted to it, and any other
// operand as it is. LRM 8.4, 6.14 and 25.9 make `null` a value of every type
// that refers, so which one it is is the type it meets, and the front end
// leaves it at a type of its own where it is compared with a value, chosen
// beside one, listed against one, or formatted.
auto NullAsTypeOf(
    const hir::TypePool& types, const WalkFrame& frame, hir::ExprId operand,
    hir::TypeId type) -> hir::ExprId;

// The two operands of a comparison, each a `null` brought to the other's type.
// Two `null`s compare as chandles do (LRM 6.14).
struct Comparands {
  hir::ExprId lhs;
  hir::ExprId rhs;
};
auto ComparandsOf(
    const hir::TypePool& types, const WalkFrame& frame, hir::ExprId lhs,
    hir::ExprId rhs) -> Comparands;

auto LowerConversionExpr(
    ExprLowerer& lowerer, WalkFrame frame,
    const slang::ast::ConversionExpression& conv, source::Span span)
    -> diag::Result<hir::Expr>;

// `operand`, which is `selector`, the expression of a case, or an expression of
// one of its items, as the value the case compares. A type reference has no
// value of its own, and whether two of them match is a constant (LRM 6.23), so
// each operand of a case over one stands for whether its type matches the
// selector's: the selector for 1, and the item to take for 1 as well.
auto LowerCaseOperand(
    ExprLowerer& lowerer, WalkFrame frame,
    const slang::ast::Expression& selector,
    const slang::ast::Expression& operand) -> diag::Result<hir::Expr>;

}  // namespace lyra::lowering::ast_to_hir
