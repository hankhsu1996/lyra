#pragma once

#include <span>
#include <vector>

#include "lyra/mir/expr_id.hpp"

// Lowering of operator-family expressions (LRM 11.4): unary, binary,
// conditional (`?:`) and conversion. An increment or decrement is a write and
// lowers with assignments.

#include "lyra/base/arena.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/binary_op.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::lowering::hir_to_mir {

// The operator a target applies to two values of one type, for a source
// operator that names one. An operator a library performs names none, nor does
// one that may leave an operand unevaluated, and neither reaches this.
auto LowerBinaryOp(hir::BinaryOp op) -> mir::BinaryOp;

// A source binary operator over two operands that are both evaluated. Takes the
// lowered operand ids (already in `block`), each as it stands, a place or a
// value -- a struct is compared by its own methods, which borrow a place
// where it lies, and every other operator reads it: an operator a library
// performs is a call of the entry that performs it, and the rest are the
// operator a target applies. `&&`, `||` and `->` may leave their second operand
// unevaluated, so they are built before both operands are lowered and never
// reach this.
auto BuildMirBinaryExpr(
    const mir::CompilationUnit& unit, mir::Builder block, hir::BinaryOp op,
    mir::ExprId lhs_named, mir::ExprId rhs_named, mir::TypeId result_type)
    -> mir::Expr;

// The conjunction and the disjunction of a fixed few `tests`, every one of them
// evaluated, appended to `block` at `type`, which each test already has: for
// truths the language evaluates all of -- a range's two bounds, the answer so
// far and the next term. A list searched only as far as the answer is open is a
// condition search instead. Having nothing to fold is not a case for the caller
// to branch on: it is the empty fold, whose value is the operator's identity.
auto BuildMirLogicalAnd(
    const mir::CompilationUnit& unit, mir::Builder block, mir::TypeId type,
    std::span<const mir::ExprId> tests) -> mir::ExprId;
auto BuildMirLogicalOr(
    const mir::CompilationUnit& unit, mir::Builder block, mir::TypeId type,
    std::span<const mir::ExprId> tests) -> mir::ExprId;

// `terms` folded by `op` over a list as long as the source makes it -- a
// membership test's items, a structure's members -- where each term standing as
// an operand of the fold before it would nest one level per term: `held`, a
// local declared in `block` holding `identity`, and one statement per term
// folding it in, so the statements stand beside each other however many there
// are. Answers with the read of `held`.
auto AccumulateMirBinary(
    const mir::CompilationUnit& unit, mir::Builder block, mir::BinaryOp op,
    mir::ExprId identity, mir::LocalId held, mir::TypeId type,
    std::span<const mir::ExprId> terms) -> mir::ExprId;

// The same for the logical folds, from the operator's own identity.
auto AccumulateMirLogicalAnd(
    const mir::CompilationUnit& unit, mir::Builder block, mir::LocalId held,
    mir::TypeId type, std::span<const mir::ExprId> tests) -> mir::ExprId;
auto AccumulateMirLogicalOr(
    const mir::CompilationUnit& unit, mir::Builder block, mir::LocalId held,
    mir::TypeId type, std::span<const mir::ExprId> tests) -> mir::ExprId;

// The operands of the run `root` heads, in the order the source wrote them: an
// operand that is the same operator stands for its own operands, unless
// `frame` binds it to a value it was evaluated to. Sound for an operator whose
// answer and whose evaluated operands are the same however a run of it is
// grouped, which `&&`, `||` and `<->` are (LRM 11.4.7) and `->` is not; a
// constraint's `&&` states each operand of its run as a constraint of its own
// (LRM 18.5).
auto RunOperands(
    const base::Arena<hir::Expr, hir::ExprId>& exprs, const WalkFrame& frame,
    const hir::BinaryExpr& root) -> std::vector<hir::ExprId>;

// An operator means the same wherever it is written, so one template over the
// pass class states it: which operations it makes of which operands, and which
// operands are evaluated only where the standard calls for them. The pass
// class's evaluation domain carries each operation out, so a constraint's
// solver reads the operator as a running program computes it. Explicit
// instantiations for the pass classes live in the implementation file.
template <ValueLowerer Lowerer>
auto LowerHirUnaryExpr(
    Lowerer& lowerer, WalkFrame frame, const hir::UnaryExpr& u,
    mir::TypeId result_type) -> diag::Result<ValueOf<Lowerer>>;
template <ValueLowerer Lowerer>
auto LowerHirBinaryExpr(
    Lowerer& lowerer, WalkFrame frame, const hir::BinaryExpr& b,
    mir::TypeId result_type) -> diag::Result<ValueOf<Lowerer>>;
template <ValueLowerer Lowerer>
auto LowerHirConditionalExpr(
    Lowerer& lowerer, WalkFrame frame, const hir::ConditionalExpr& c,
    mir::TypeId result_type) -> diag::Result<ValueOf<Lowerer>>;
// An expression of `null`'s type taken as a value of `type` (LRM 8.4, 6.14,
// 25.9): `null` itself is the null of `type`, decided by nothing it carries,
// and a conditional choosing among `null`s is the conditional at `type`, its
// predicate evaluated as written and each arm taken the same way. `null`'s
// type is no MIR type: it is a value of whichever type refers where it is
// used, so it reaches MIR only here, at the type its use gives it.
template <ValueLowerer Lowerer>
auto LowerNullAt(
    Lowerer& lowerer, WalkFrame frame, const hir::Expr& source,
    mir::TypeId type) -> diag::Result<ValueOf<Lowerer>>;
template <ValueLowerer Lowerer>
auto LowerHirConversionExpr(
    Lowerer& lowerer, WalkFrame frame, const hir::ConversionExpr& cv,
    mir::TypeId result_type) -> diag::Result<ValueOf<Lowerer>>;

}  // namespace lyra::lowering::hir_to_mir
