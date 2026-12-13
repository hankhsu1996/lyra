#pragma once

#include <concepts>
#include <expected>
#include <utility>

#include "lyra/base/arena.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/pattern.hpp"
#include "lyra/hir/pattern_id.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/expr.hpp"

namespace lyra::lowering::hir_to_mir {

// What the expression lowering needs of a pass class to state what an
// expression means: recurse into an operand, read or named, reach the HIR
// expression arena and the enclosing module, and hand each operation the
// expression means to the pass class's evaluation domain, which realizes it.
// The handler of each form is one template constrained on this, so a form
// means one thing whichever domain carries it out -- the program a process
// runs, or the terms a constraint's solver reads. It is deliberately not a
// base class: the pass classes build different things and share no v-table.
template <typename L>
concept ValueLowerer = requires(L& lowerer, hir::ExprId id, WalkFrame frame) {
  typename L::Domain;
  {
    lowerer.LowerOperand(id, frame)
  } -> std::same_as<diag::Result<typename L::Domain::Value>>;
  {
    lowerer.LowerNamedOperand(id, frame)
  } -> std::same_as<diag::Result<typename L::Domain::Value>>;
  { lowerer.DomainAt(frame) } -> std::same_as<typename L::Domain>;
  {
    lowerer.HirExprs()
  } -> std::convertible_to<const base::Arena<hir::Expr, hir::ExprId>&>;
  lowerer.Owner();
};

// The value an expression lowered by `L` is, and the operand an operation of
// its domain takes once that value is added where the operation is written.
template <typename L>
using ValueOf = typename L::Domain::Value;
template <typename L>
using OperandOf = typename L::Domain::Operand;

// The operand `id` evaluated where `frame` stands.
template <ValueLowerer L>
auto LowerAndAddOperand(L& lowerer, const WalkFrame& frame, hir::ExprId id)
    -> diag::Result<OperandOf<L>> {
  auto lowered = lowerer.LowerOperand(id, frame);
  if (!lowered) return std::unexpected(std::move(lowered.error()));
  return lowerer.DomainAt(frame).Add(*std::move(lowered));
}

// The same operand named rather than read -- a place where it names storage --
// for an operation that settles how it takes the operand once it knows which
// operation it is.
template <ValueLowerer L>
auto LowerAndAddNamed(L& lowerer, const WalkFrame& frame, hir::ExprId id)
    -> diag::Result<OperandOf<L>> {
  auto lowered = lowerer.LowerNamedOperand(id, frame);
  if (!lowered) return std::unexpected(std::move(lowered.error()));
  return lowerer.DomainAt(frame).Add(*std::move(lowered));
}

// A pass class that lowers into a body a program runs: besides evaluating, it
// names storage -- a part as a place, the target of a write -- and evaluates
// for effect alone. The procedural-body pass and the structural-scope pass
// both satisfy it.
template <typename L>
concept ExprLowerer =
    ValueLowerer<L> &&
    requires(L& lowerer, const hir::Expr& expr, WalkFrame frame) {
      {
        lowerer.LowerExpr(expr, frame)
      } -> std::same_as<diag::Result<mir::Expr>>;
      {
        lowerer.LowerAsPlace(expr, frame)
      } -> std::same_as<diag::Result<mir::Expr>>;
      {
        lowerer.LowerIgnoredExpr(expr, frame)
      } -> std::same_as<diag::Result<mir::Expr>>;
      {
        lowerer.LowerAccessPath(expr, frame)
      } -> std::same_as<diag::Result<AccessPath>>;
      {
        lowerer.LowerLhsExpr(expr, frame)
      } -> std::same_as<diag::Result<AccessPath>>;
      {
        lowerer.HirPatterns()
      }
      -> std::convertible_to<const base::Arena<hir::Pattern, hir::PatternId>&>;
    };

}  // namespace lyra::lowering::hir_to_mir
