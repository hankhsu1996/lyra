#pragma once

// Lowering of CallExpression (LRM 13.x subroutine calls and 8.x method calls).
// Handles system subroutines, user-defined subroutines, type method calls, and
// the array methods whose `with` clause binds an iterator (LRM 7.12).

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/lowering/ast_to_hir/expression/expr_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span.hpp"

namespace slang::ast {
class CallExpression;
class Expression;
}  // namespace slang::ast

namespace lyra::lowering::ast_to_hir {

auto LowerCallExpr(
    ExprLowerer& lowerer, WalkFrame frame,
    const slang::ast::CallExpression& call, source::Span span)
    -> diag::Result<hir::Expr>;

// Whether `call`, a call of a built-in `randomize`, is a class's (LRM 18.6.1)
// rather than the scope randomize of the `std` package (LRM 18.12).
auto IsClassRandomize(const slang::ast::CallExpression& call) -> bool;

// Whether the text of `expr` asks an event for its triggered state (LRM
// 15.5.3).
auto ReadsTriggeredState(const slang::ast::Expression& expr) -> bool;

}  // namespace lyra::lowering::ast_to_hir
