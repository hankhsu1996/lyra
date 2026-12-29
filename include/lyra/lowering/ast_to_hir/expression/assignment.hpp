#pragma once

// Lowering of assignment-shaped expressions: Assignment (LRM 11.4.1) and
// IncDec (LRM 11.4.2 increment/decrement).

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/lowering/ast_to_hir/expression/expr_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span.hpp"

namespace slang::ast {
class AssignmentExpression;
class UnaryExpression;
}  // namespace slang::ast

namespace lyra::lowering::ast_to_hir {

// Either stands outside a procedure too: a loop generate's step (LRM 27.4)
// gives a genvar a value with an assignment operator, or with an increment or a
// decrement, in a construction that runs before the simulation does.
auto LowerAssignmentExpr(
    ExprLowerer& lowerer, WalkFrame frame,
    const slang::ast::AssignmentExpression& as, source::Span span)
    -> diag::Result<hir::Expr>;

auto LowerIncDecExpr(
    ExprLowerer& lowerer, WalkFrame frame,
    const slang::ast::UnaryExpression& un, source::Span span)
    -> diag::Result<hir::Expr>;

}  // namespace lyra::lowering::ast_to_hir
