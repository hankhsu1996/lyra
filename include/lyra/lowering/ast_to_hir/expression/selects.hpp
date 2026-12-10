#pragma once

// Lowering of access/projection expressions: ElementSelect (LRM 11.5.1),
// RangeSelect (LRM 11.5.1 part-select / indexed part-select), and
// MemberAccess (LRM 11.5.2 struct/union member access). Both procedural and
// structural contexts.

#include <cstdint>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/source_span.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/range_bounds.hpp"
#include "lyra/lowering/ast_to_hir/expression/expr_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"

namespace slang::ast {
class ElementSelectExpression;
class Expression;
class MemberAccessExpression;
class RangeSelectExpression;
class ClassPropertySymbol;
}  // namespace slang::ast

namespace lyra::lowering::ast_to_hir {

class ProcessLowerer;

// LRM 7.10.1 `$` (UnboundedLiteral) in a queue index / slice bound: the last
// index of the queue the enclosing select is taken from, and a diagnostic where
// no queue select encloses it. A queue is a dynamic type, so `$` only ever
// appears in procedural code.
auto LowerUnboundedLiteralProc(
    ProcessLowerer& proc, WalkFrame frame, diag::SourceSpan span)
    -> diag::Result<hir::Expr>;

// An access/projection's meaning is independent of the enclosing scope, so one
// template over the pass class serves both the procedural and structural
// contexts; explicit instantiations live in the implementation file.
template <ExprLowerer Lowerer>
auto LowerElementSelectExpr(
    Lowerer& lowerer, WalkFrame frame,
    const slang::ast::ElementSelectExpression& sel, diag::SourceSpan span)
    -> diag::Result<hir::Expr>;
template <ExprLowerer Lowerer>
auto LowerRangeSelectExpr(
    Lowerer& lowerer, WalkFrame frame,
    const slang::ast::RangeSelectExpression& sel, diag::SourceSpan span)
    -> diag::Result<hir::Expr>;
template <ExprLowerer Lowerer>
auto LowerMemberAccessExpr(
    Lowerer& lowerer, WalkFrame frame,
    const slang::ast::MemberAccessExpression& sel, diag::SourceSpan span)
    -> diag::Result<hir::Expr>;

// `bound`, a bound of a range the front end settled as it elaborated the object
// being lowered, which can differ between the objects one text builds: one of
// the values the object is constructed with where the code is a constructed
// scope's, and `bound` itself where it is not, as the `int` every bound of a
// range is (LRM 7.4.1).
auto ElaborationConstant(
    const WalkFrame& frame, const hir::BuiltinHirTypes& builtins,
    std::int64_t bound, diag::SourceSpan span) -> hir::Expr;

// `index`, naming an element of `base` (LRM 11.5.1, 11.4.14.4), in the
// numbering HIR gives `base`. Where that is the front end's, it is lowered as
// it is written. Where HIR numbers `base` from zero, the front end's numbering
// of it differs between the objects one text builds -- a part-select's indices
// are the ones it selects -- so it is moved by the lowest index the front end
// gives `base`, an elaboration constant. One the front end builds itself --
// for the part of a connection it hands each instance of an array (LRM
// 23.3.3.5, 28.3.6), or each port a port expression joins (LRM 23.2.2.1) --
// is moved as it is built, the one number it then is in every object.
template <ExprLowerer Lowerer>
auto LowerIndex(
    Lowerer& lowerer, WalkFrame frame, const slang::ast::Expression& base,
    const slang::ast::Expression& index, diag::SourceSpan span)
    -> diag::Result<hir::Expr>;

// The bounds `range` names a run of elements of `base` by: each bound naming
// an element as `LowerIndex` lowers one, and an indexed part-select's width
// as it is written, since it names no element.
template <ExprLowerer Lowerer>
auto LowerRangeBounds(
    Lowerer& lowerer, WalkFrame frame, const slang::ast::Expression& base,
    const slang::ast::RangeSelectExpression& range, diag::SourceSpan span)
    -> diag::Result<hir::RangeBounds>;

}  // namespace lyra::lowering::ast_to_hir
