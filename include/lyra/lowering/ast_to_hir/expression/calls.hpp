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
}  // namespace slang::ast

namespace lyra::lowering::ast_to_hir {

// A call's meaning is independent of the enclosing scope, so one template over
// the pass class serves both the procedural and structural contexts; explicit
// instantiations live in the implementation file. The LRM 7.12 `with`-clause
// iteration element is the clause's own binding, reached without the enclosing
// scope's variable storage, so nothing here is procedural-only.
template <ExprLowerer Lowerer>
auto LowerCallExpr(
    Lowerer& lowerer, WalkFrame frame, const slang::ast::CallExpression& call,
    source::Span span) -> diag::Result<hir::Expr>;

// Whether `call`, a call of a built-in `randomize`, is a class's (LRM 18.6.1)
// rather than the scope randomize of the `std` package (LRM 18.12).
auto IsClassRandomize(const slang::ast::CallExpression& call) -> bool;

}  // namespace lyra::lowering::ast_to_hir
