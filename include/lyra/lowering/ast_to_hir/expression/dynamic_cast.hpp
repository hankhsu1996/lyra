#pragma once

// Lowering of the LRM 6.24.2 dynamic cast (`$cast`), whose destination is
// written only where the assignment turns out to be valid.

#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/source_span.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/lowering/ast_to_hir/expression/expr_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"

namespace slang::ast {
class CallExpression;
}  // namespace slang::ast

namespace lyra::lowering::ast_to_hir {

// Whether this call is the construct below, which is resolved apart from every
// other system subroutine.
[[nodiscard]] auto IsDynamicCast(const slang::ast::CallExpression& call)
    -> bool;

// The destination is an lvalue rather than a value, and it is written only
// where the assignment is valid, so the call is resolved ahead of the argument
// loop: the generic loop hands every actual to whoever consumes the call, and
// here the first one is not an operand of anything.
template <ExprLowerer Lowerer>
auto LowerDynamicCastExpr(
    Lowerer& lowerer, WalkFrame frame, const slang::ast::CallExpression& call,
    diag::SourceSpan span) -> diag::Result<hir::Expr>;

}  // namespace lyra::lowering::ast_to_hir
