#pragma once

// Lowering of aggregate value-construction expressions: Concatenation
// (LRM 11.4.12), StreamingConcatenation (LRM 11.4.14), Replication
// (LRM 11.4.12.1), AssignmentPattern (LRM 10.9.1 `'{...}` positional and
// structured forms), ReplicatedAssignmentPattern (LRM 10.9.1 replicated form),
// and NewArray (LRM 7.5.1 dynamic-array constructor).

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/lowering/ast_to_hir/expression/expr_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span.hpp"

namespace slang::ast {
class AssignmentPatternExpressionBase;
class ConcatenationExpression;
class NewArrayExpression;
class NewClassExpression;
class ReplicatedAssignmentPatternExpression;
class ReplicationExpression;
class SimpleAssignmentPatternExpression;
class StreamingConcatenationExpression;
class StructuredAssignmentPatternExpression;
}  // namespace slang::ast

namespace lyra::lowering::ast_to_hir {

auto LowerConcatExpr(
    ExprLowerer& lowerer, WalkFrame frame,
    const slang::ast::ConcatenationExpression& cc, source::Span span)
    -> diag::Result<hir::Expr>;
auto LowerStreamingConcatExpr(
    ExprLowerer& lowerer, WalkFrame frame,
    const slang::ast::StreamingConcatenationExpression& sc, source::Span span)
    -> diag::Result<hir::Expr>;
auto LowerAssignmentPatternFromElements(
    ExprLowerer& lowerer, WalkFrame frame,
    const slang::ast::AssignmentPatternExpressionBase& ap, source::Span span)
    -> diag::Result<hir::Expr>;
auto LowerReplicatedAssignmentPatternExpr(
    ExprLowerer& lowerer, WalkFrame frame,
    const slang::ast::ReplicatedAssignmentPatternExpression& rp,
    source::Span span) -> diag::Result<hir::Expr>;
auto LowerAssociativeAssignmentPattern(
    ExprLowerer& lowerer, WalkFrame frame,
    const slang::ast::StructuredAssignmentPatternExpression& ap,
    source::Span span) -> diag::Result<hir::Expr>;

// The assignment-pattern dispatch by slang kind: the positional `'{a, b}` form
// and the structured `'{index: value}` form. Each selects its target-specific
// lowering (associative / dynamic-array / positional), so the expression
// dispatcher delegates to one entry per slang kind.
auto LowerSimpleAssignmentPattern(
    ExprLowerer& lowerer, WalkFrame frame,
    const slang::ast::SimpleAssignmentPatternExpression& ap, source::Span span)
    -> diag::Result<hir::Expr>;
auto LowerStructuredAssignmentPattern(
    ExprLowerer& lowerer, WalkFrame frame,
    const slang::ast::StructuredAssignmentPatternExpression& ap,
    source::Span span) -> diag::Result<hir::Expr>;

auto LowerReplicationExpr(
    ExprLowerer& lowerer, WalkFrame frame,
    const slang::ast::ReplicationExpression& rp, source::Span span)
    -> diag::Result<hir::Expr>;

// The dynamic-array constructor `new[N]` (LRM 7.5.1), which the clause admits
// on the right-hand side of a variable declaration assignment as well as a
// blocking procedural one -- and a declaration's initializer runs at time zero
// with the rest of them, so the storage it allocates is simulation-time
// storage either way.
auto LowerNewArrayExpr(
    ExprLowerer& lowerer, WalkFrame frame,
    const slang::ast::NewArrayExpression& na, source::Span span)
    -> diag::Result<hir::Expr>;

// The class constructor `new` (LRM 8.5), which yields a handle.
auto LowerNewClassExpr(
    ExprLowerer& lowerer, WalkFrame frame,
    const slang::ast::NewClassExpression& nc, source::Span span)
    -> diag::Result<hir::Expr>;

}  // namespace lyra::lowering::ast_to_hir
